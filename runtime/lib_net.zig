//! The network calls behind java.net and java.net.http (clj/net.clj): name
//! resolution and one HTTP/1.1 exchange on Zig's std.http.Client, TLS with
//! the system CA bundle. Each native is one call, which parks its fiber
//! while it waits (an exchange runs on a thread of its own); the classes
//! around them (redirects, authenticators, cookies, body handlers) are
//! Clojure. Network memory is the page allocator's, outside the value heap:
//! an I/O path, not a hot one, and every allocation is freed by the call
//! that made it except the client's CA bundle and connection pool.
const std = @import("std");
const sys = @import("sys");
const value = @import("value.zig");
const err = @import("err.zig");
const coll = @import("coll.zig");
const num = @import("num.zig");
const str = @import("str.zig");
const lib_str = @import("lib_str.zig");
const limits = @import("limits.zig");
const builtins = @import("builtins.zig");
const Entry = builtins.Entry;
const arity = builtins.implArity;
const strArg = builtins.strArg;
const Value = value.Value;
const E = err.Error;

const raw = @import("raw.zig");
const gpa = raw.page;

var client: ?std.http.Client = null;
var cert_file_err: ?anyerror = null;

fn theClient() *std.http.Client {
    if (client == null) {
        const io = sys.threadedIo();
        client = .{ .allocator = gpa.stdAlloc(), .io = io };
        // SSL_CERT_FILE names the bundle where the system's is elsewhere;
        // a client with `now` set does not rescan the system's. Surface any
        // load failure on TLS connections instead of silently falling back to
        // system CAs.
        if (sys.getenv("SSL_CERT_FILE")) |p| {
            if (p.len > 0) {
                const now = std.Io.Clock.real.now(io);
                const add_res = if (std.fs.path.isAbsolute(p))
                    client.?.ca_bundle.addCertsFromFilePathAbsolute(gpa.stdAlloc(), io, now, p)
                else
                    client.?.ca_bundle.addCertsFromFilePath(gpa.stdAlloc(), io, now, std.Io.Dir.cwd(), p);
                if (add_res) |_| {
                    if (client.?.ca_bundle.map.count() > 0) {
                        client.?.now = now;
                    } else {
                        std.debug.print("snabb: SSL_CERT_FILE '{s}' contained no usable certificates\n", .{p});
                        cert_file_err = error.CertificateBundleLoadFailure;
                    }
                } else |e| {
                    std.debug.print("snabb: failed to load SSL_CERT_FILE '{s}': {s}\n", .{ p, @errorName(e) });
                    cert_file_err = error.CertificateBundleLoadFailure;
                }
            }
        }
    }
    return &client.?;
}

/// A network error as the Java exception HttpClient throws for it.
fn netError(e: anyerror, host: []const u8) E {
    return switch (e) {
        error.ConnectionRefused, error.NetworkUnreachable, error.ConnectionTimedOut, error.HostUnreachable => err.throwf(.ConnectException, "", .{}),
        error.UnknownHostName, error.NameServerFailure, error.TemporaryNameServerFailure, error.HostLacksNetworkAddresses, error.NoAddressReturned => err.throwf(.ConnectException, "", .{}),
        error.TlsInitializationFailed, error.TlsFailure, error.TlsAlert, error.TlsCertificateNotVerified, error.CertificateBundleLoadFailure => err.throwf(.SSLHandshakeException, "{s}: {s}", .{ host, @errorName(e) }),
        error.UnsupportedUriScheme => err.throwf(.IllegalArgumentException, "invalid URI scheme", .{}),
        error.UriMissingHost => err.throwf(.IllegalArgumentException, "unsupported URI", .{}),
        error.StreamTooLong => err.throwf(.IOException, "response body over limits.http_body_max", .{}),
        else => err.throwf(.IOException, "{s}", .{@errorName(e)}),
    };
}

// ---------------------------------------------------------------- off thread
// std.http.Client blocks in its reads and writes, so an exchange runs on an
// OS thread of its own while the fiber that asked parks on a pipe the
// thread writes when it is done: the other fibers run meanwhile, a server
// in the same script included. The thread touches no value, only the
// page allocator and the client, whose connection pool is thread-safe;
// the client is made before any thread starts, and its certificate rescan
// is locked as std's own is.

fn offThread(comptime f: anytype, job: anytype) E!void {
    const fiber = @import("lib_fiber.zig");
    _ = theClient();
    const fds = sys.pipe2(.{ .CLOEXEC = true }) catch return err.throwf(.IOException, "pipe failed", .{});
    defer sys.close(fds[0]);
    const Run = struct {
        fn run(j: @TypeOf(job), w: posix.fd_t) void {
            f(j);
            _ = sys.write(w, "x") catch {};
            sys.close(w);
        }
    };
    const t = std.Thread.spawn(.{}, Run.run, .{ job, fds[1] }) catch {
        sys.close(fds[1]);
        return err.throwf(.OutOfMemoryError, "unable to create native thread", .{});
    };
    // Parked until the thread is done; the exchange cannot be abandoned
    // halfway, so a wait that fails still waits for it.
    var tries: u32 = 0;
    while (tries < std.math.maxInt(u32)) : (tries += 1) {
        const w = fiber.park(0, fds[0], posix.POLL.IN, -1) catch .none;
        if (w == .fd) break;
    }
    t.join();
}

const Exchange = struct {
    arena: raw.Arena,
    method: std.http.Method,
    uri: std.Uri,
    host: []const u8,
    user_agent: std.http.Client.Request.Headers.Value,
    content_type: std.http.Client.Request.Headers.Value,
    authorization: std.http.Client.Request.Headers.Value,
    /// A Host the script set (http-kit's client allows it; HttpClient does not).
    host_header: std.http.Client.Request.Headers.Value = .default,
    hdrs: []std.http.Header,
    body: ?[]const u8,
    // The response, in the arena.
    status: i64 = 0,
    version: std.http.Version = .@"HTTP/1.1",
    head: raw.List(std.http.Header) = .empty,
    resp: []u8 = &.{},
    fail: ?anyerror = null,
};

fn exchange(j: *Exchange) void {
    exchangeOr(j) catch |e| {
        // A pooled keep-alive connection the server has since closed (it
        // was killed, or restarted on the port) fails at once. Java's
        // HttpClient sends an idempotent request again on a new connection;
        // so does this, once (T261: view's health checks failed for 30 s).
        // The pool may hold several such connections (one per request that
        // was in flight together), each now marked closing as it fails, so
        // try past all of them: at most the pool's size, then a new one.
        var last = e;
        var tries: usize = 0;
        while (stale(last) and idempotent(j.method) and tries <= theClient().connection_pool.free_size) : (tries += 1) {
            j.head = .empty;
            j.status = 0;
            j.resp = &.{};
            exchangeOr(j) catch |e2| {
                last = e2;
                continue;
            };
            return;
        }
        j.fail = last;
    };
}

fn stale(e: anyerror) bool {
    return switch (e) {
        error.WriteFailed, error.ReadFailed, error.EndOfStream, error.HttpConnectionClosing, error.ConnectionResetByPeer, error.BrokenPipe => true,
        else => false,
    };
}

fn idempotent(m: std.http.Method) bool {
    return switch (m) {
        .GET, .HEAD, .PUT, .DELETE, .OPTIONS, .TRACE => true,
        else => false,
    };
}

fn exchangeOr(j: *Exchange) !void {
    const c = theClient();
    const conn = try connect(c, j.uri, j.host);
    var req = try c.request(j.method, j.uri, .{
        .connection = conn,
        .redirect_behavior = .unhandled,
        .keep_alive = true,
        .headers = .{
            .user_agent = j.user_agent,
            .accept_encoding = .omit,
            .content_type = j.content_type,
            .authorization = j.authorization,
            .host = j.host_header,
        },
        .extra_headers = j.hdrs,
    });
    defer req.deinit();
    // A failed exchange leaves the connection unfit to reuse: std's deinit
    // pools one whose request failed before the response began, so a dead
    // keep-alive connection was handed out again for every later request.
    errdefer req.connection.?.closing = true;
    // Nothing is decompressed, and no Accept-Encoding is sent of our own, as
    // HttpClient sends none; a response in any encoding the script asked
    // for comes back as its bytes, with its Content-Encoding, as Java's
    // does (babashka.http-client asks for gzip and inflates it itself).
    req.accept_encoding = @splat(true);
    if (j.body) |b| {
        req.transfer_encoding = .{ .content_length = b.len };
        var bw = try req.sendBodyUnflushed(&.{});
        try bw.writer.writeAll(b);
        try bw.end();
        try req.connection.?.flush();
    } else {
        try req.sendBodiless();
    }
    var response = try req.receiveHead(&.{});
    // The head's bytes die when the body is read: copy the headers first.
    const a = j.arena.allocator();
    var it = response.head.iterateHeaders();
    while (it.next()) |h| {
        if (j.head.items().len == limits.http_headers_max) break;
        try j.head.append(a, .{ .name = try a.dupe(u8, h.name), .value = try a.dupe(u8, h.value) });
    }
    j.status = @backingInt(response.head.status);
    j.version = response.head.version;
    var transfer: [64]u8 = undefined;
    const rd = bodyReader(&response, &transfer);
    j.resp = rd.allocRemaining(a.stdAlloc(), .limited(limits.http_body_max)) catch |e| switch (e) {
        error.ReadFailed => return response.bodyErr() orelse error.ReadFailed,
        else => return e,
    };
}

/// The response's body, as HttpClient reads it. Zig's Response.reader reads
/// none for PUT or TRACE (Method.responseHasBody), where servers send one:
/// Chrome's PUT /json/new answers with its target's JSON. Only a HEAD's
/// response and a 1xx, 204 or 304 end at the head (RFC 9112, 6.3): read as
/// an empty body, so the connection goes back to the pool rather than
/// waiting for an end of stream a kept-alive server never sends.
fn bodyReader(response: *std.http.Client.Response, transfer: []u8) *std.Io.Reader {
    const head = &response.head;
    const req = response.request;
    const bodiless = req.method == .HEAD or head.status.class() == .informational or
        head.status == .no_content or head.status == .not_modified;
    if (bodiless) return req.reader.bodyReader(transfer, .none, 0);
    return req.reader.bodyReader(transfer, head.transfer_encoding, head.content_length);
}

fn oom() E {
    return err.throwf(.OutOfMemoryError, "no memory for an HTTP request", .{});
}

/// (http-send* method url headers body) -> [status version headers body],
/// headers a flat vector of names and values as the server sent them,
/// body a byte[]. headers in are flat too; body is a byte[] or nil. No
/// redirects are followed and nothing is decompressed, as HttpClient does.
fn httpSend(args: []Value) E!Value {
    try arity(args, 4, "http-send*");
    try @import("lib_sim.zig").guardSyscall("http-send*");
    const method_name = try strArg(args[0], "method");
    const method = std.meta.stringToEnum(std.http.Method, method_name) orelse
        return err.throwf(.IllegalArgumentException, "invalid method: {s}", .{method_name});
    // Everything the thread reads is copied out of the heap first.
    var j: Exchange = .{
        .arena = raw.Arena.init(gpa),
        .method = method,
        .uri = undefined,
        .host = "",
        .user_agent = .{ .override = "Java-http-client/25.0.4" },
        .content_type = .omit,
        .authorization = .default,
        .hdrs = &.{},
        .body = null,
    };
    defer j.arena.deinit();
    const a = j.arena.allocator();
    const url = a.dupe(u8, try strArg(args[1], "url")) catch return oom();
    j.uri = std.Uri.parse(url) catch return err.throwf(.IllegalArgumentException, "invalid URI: {s}", .{url});
    var host_buf: [std.Io.net.HostName.max_len]u8 = undefined;
    const host_name: []const u8 = if (std.Io.net.HostName.fromUri(j.uri, &host_buf)) |h| h.bytes else |_| "";
    j.host = a.dupe(u8, host_name) catch return oom();

    var hdrs: [limits.http_headers_max]std.http.Header = undefined;
    var nh: usize = 0;
    if (args[2] != .nil) {
        if (!args[2].is(.vector)) return err.throwf(.IllegalArgumentException, "headers must be a vector", .{});
        const len = coll.vecCount(args[2]);
        var i: u32 = 0;
        while (i + 1 < len) : (i += 2) {
            const n = a.dupe(u8, try strArg(coll.vecNth(args[2], i), "header name")) catch return oom();
            const v = a.dupe(u8, try strArg(coll.vecNth(args[2], i + 1), "header value")) catch return oom();
            if (std.ascii.eqlIgnoreCase(n, "user-agent")) {
                j.user_agent = .{ .override = v };
            } else if (std.ascii.eqlIgnoreCase(n, "content-type")) {
                j.content_type = .{ .override = v };
            } else if (std.ascii.eqlIgnoreCase(n, "authorization")) {
                j.authorization = .{ .override = v };
            } else if (std.ascii.eqlIgnoreCase(n, "host")) {
                j.host_header = .{ .override = v };
            } else {
                if (nh == hdrs.len) return err.throwf(.IllegalArgumentException, "too many headers (limits.http_headers_max)", .{});
                hdrs[nh] = .{ .name = n, .value = v };
                nh += 1;
            }
        }
    }
    j.hdrs = hdrs[0..nh];
    // A method that carries a body sends an empty one rather than none.
    j.body = if (args[3] != .nil) (a.dupe(u8, try lib_str.bytesArg(args[3])) catch return oom()) else if (method.requestHasBody()) "" else null;

    try offThread(exchange, &j);
    if (j.fail) |e| return netError(e, j.host);

    var hv = coll.empty_vector;
    for (j.head.items()) |h| {
        hv = try coll.vecConj(hv, try str.fromBytes(h.name));
        hv = try coll.vecConj(hv, try str.fromBytes(h.value));
    }
    const version: []const u8 = switch (j.version) {
        .@"HTTP/1.0" => "HTTP_1_0",
        .@"HTTP/1.1" => "HTTP_1_1",
    };
    return coll.vectorFrom(&.{ try num.makeLong(j.status), try str.fromBytes(version), hv, try lib_str.byteArray(j.resp) });
}

/// A connection to uri's host. std connects to each of the host's
/// addresses at once and keeps the first to answer, so an unreachable IPv6
/// address no longer hangs it. TLS verifies the certificate against the
/// host name. On the exchange's thread, so its errors are plain.
fn connect(c: *std.http.Client, uri: std.Uri, host: []const u8) !*std.http.Client.Connection {
    const protocol = std.http.Client.Protocol.fromUri(uri) orelse return error.UnsupportedUriScheme;
    if (protocol == .tls) {
        if (cert_file_err) |e| return e;
    }
    const port: u16 = uri.port orelse switch (protocol) {
        .plain => 80,
        .tls => 443,
    };
    if (host.len == 0) return error.UriMissingHost;
    const name = std.Io.net.HostName.init(host) catch return error.UnknownHostName;
    return c.connectTcpOptions(.{ .host = name, .port = port, .protocol = protocol });
}

/// (net-resolve* host) -> the host's addresses as strings, IPv4 first, or
/// UnknownHostException.
fn resolve(args: []Value) E!Value {
    try arity(args, 1, "net-resolve*");
    const host = try strArg(args[0], "host");
    const list = getAddressList(gpa, host, 0) catch
        return err.throwf(.UnknownHostException, "{s}: Name or service not known", .{host});
    defer list.deinit();
    var out = coll.empty_vector;
    inline for (.{ std.posix.AF.INET, std.posix.AF.INET6 }) |fam| {
        for (list.addrs) |a| {
            if (a.any.family != fam) continue;
            var buf: [64]u8 = undefined;
            var w = std.Io.Writer.fixed(&buf);
            a.format(&w) catch continue;
            var s = w.buffered();
            // Address.format writes the port; strip it, and IPv6's brackets.
            if (std.mem.lastIndexOfScalar(u8, s, ':')) |i| s = s[0..i];
            if (s.len > 1 and s[0] == '[') s = s[1 .. s.len - 1];
            out = try coll.vecConj(out, try str.fromBytes(s));
        }
    }
    return out;
}

/// (net-hostname*) -> this machine's name, from uname.
fn hostname(args: []Value) E!Value {
    try arity(args, 0, "net-hostname*");
    const u = std.posix.uname();
    return str.fromBytes(std.mem.sliceTo(&u.nodename, 0));
}

// ---------------------------------------------------------------- sockets
// java.net.Socket and ServerSocket, and the channels over them (clj/net.clj):
// a socket is its descriptor, a long.

const posix = std.posix;
const IpAddress = std.Io.net.IpAddress;

/// A socket address as the socket calls take it (Address before Zig
/// 0.16 moved networking into std.Io).
const Address = extern union {
    any: posix.sockaddr,
    in: posix.sockaddr.in,
    in6: posix.sockaddr.in6,
    un: posix.sockaddr.un,

    fn initUnix(path: []const u8) error{NameTooLong}!Address {
        var a: Address = .{ .un = .{ .family = posix.AF.UNIX, .path = @splat(0) } };
        if (path.len >= a.un.path.len) return error.NameTooLong;
        @memcpy(a.un.path[0..path.len], path);
        return a;
    }

    fn fromIp(ip: IpAddress) Address {
        return switch (ip) {
            .ip4 => |v| .{ .in = .{ .port = std.mem.nativeToBig(u16, v.port), .addr = @bitCast(v.bytes) } },
            .ip6 => |v| .{ .in6 = .{ .port = std.mem.nativeToBig(u16, v.port), .flowinfo = v.flow, .addr = v.bytes, .scope_id = v.interface.index } },
        };
    }

    fn toIp(a: *const Address) IpAddress {
        return switch (a.any.family) {
            posix.AF.INET6 => .{ .ip6 = .{ .port = std.mem.bigToNative(u16, a.in6.port), .bytes = a.in6.addr, .flow = a.in6.flowinfo, .interface = .{ .index = a.in6.scope_id } } },
            else => .{ .ip4 = .{ .port = std.mem.bigToNative(u16, a.in.port), .bytes = @bitCast(a.in.addr) } },
        };
    }

    fn parseIp(host: []const u8, port: u16) !Address {
        return fromIp(try IpAddress.parse(host, port));
    }

    fn initPosix(p: *const posix.sockaddr) Address {
        var a: Address = undefined;
        switch (p.family) {
            posix.AF.INET => a.in = @as(*const posix.sockaddr.in, @ptrCast(@alignCast(p))).*,
            posix.AF.INET6 => a.in6 = @as(*const posix.sockaddr.in6, @ptrCast(@alignCast(p))).*,
            else => a.un = @as(*const posix.sockaddr.un, @ptrCast(@alignCast(p))).*,
        }
        return a;
    }

    fn getPort(a: *const Address) u16 {
        return switch (a.any.family) {
            posix.AF.INET, posix.AF.INET6 => a.toIp().getPort(),
            else => 0,
        };
    }

    fn getOsSockLen(a: *const Address) posix.socklen_t {
        return switch (a.any.family) {
            posix.AF.INET => @sizeOf(posix.sockaddr.in),
            posix.AF.INET6 => @sizeOf(posix.sockaddr.in6),
            else => @sizeOf(posix.sockaddr.un),
        };
    }

    /// The address and port, [IPv6]:port as Java prints them.
    pub fn format(a: *const Address, w: *std.Io.Writer) std.Io.Writer.Error!void {
        try a.toIp().format(w);
    }
};

const AddressList = struct {
    addrs: []Address,

    fn deinit(l: AddressList) void {
        gpa.free(l.addrs);
    }
};

/// The host's addresses with port, by std's resolver (/etc/hosts, then DNS).
fn getAddressList(a: raw.Allocator, host: []const u8, port: u16) !AddressList {
    var out: raw.List(Address) = .empty;
    errdefer out.deinit(a);
    if (IpAddress.parse(host, port)) |ip| {
        try out.append(a, .fromIp(ip));
        return .{ .addrs = try out.toOwnedSlice(a) };
    } else |_| {}
    const io = sys.threadedIo();
    const name = std.Io.net.HostName.init(host) catch return error.UnknownHostName;
    var results: [32]std.Io.net.HostName.LookupResult = undefined;
    var queue: std.Io.Queue(std.Io.net.HostName.LookupResult) = .init(&results);
    try name.lookup(io, &queue, .{ .port = port });
    while (queue.getOne(io)) |r| switch (r) {
        .address => |ip| try out.append(a, .fromIp(ip)),
        .canonical_name => {},
    } else |e| switch (e) {
        error.Closed => {},
        error.Canceled => return e,
    }
    if (out.items().len == 0) return error.UnknownHostName;
    return .{ .addrs = try out.toOwnedSlice(a) };
}

fn fdArg(v: Value) E!posix.fd_t {
    const n = try num.toLong(v);
    if (n < 0 or n > std.math.maxInt(i32)) return err.throwf(.SocketException, "Socket is closed", .{});
    return @intCast(n);
}

fn msArg(v: Value) E!i32 {
    const n = try num.toLong(v);
    return if (n <= 0) -1 else @intCast(@min(n, std.math.maxInt(i32)));
}

/// Waits for fd to be ready for events; false on timeout (ms < 0 waits).
/// The fiber parks meanwhile, so the others (a server in the same script)
/// run; ms 0 only looks.
fn waitFd(fd: posix.fd_t, events: i16, ms: i32) E!bool {
    if (ms == 0) {
        var fds = [_]posix.pollfd{.{ .fd = fd, .events = events, .revents = 0 }};
        const n = posix.poll(&fds, 0) catch return err.throwf(.SocketException, "poll failed", .{});
        return n > 0;
    }
    const rt = @import("rt.zig");
    const gen = rt.fdGen(fd);
    const woke = (try @import("lib_fiber.zig").park(0, fd, events, ms)) == .fd;
    // Closed while this fiber waited: the number may name another socket now.
    if (rt.fdGen(fd) != gen) return err.throwf(.SocketException, "Socket closed", .{});
    return woke;
}

/// (sock-connect* host port timeout-ms) -> a connected descriptor, IPv4
/// first; ConnectException when refused, SocketTimeoutException past the
/// timeout (0 waits as long as the system does).
fn sockConnect(args: []Value) E!Value {
    try arity(args, 3, "sock-connect*");
    try @import("lib_sim.zig").guardSyscall("sock-connect*");
    const host = try strArg(args[0], "host");
    const port_l = try num.toLong(args[1]);
    if (port_l < 0 or port_l > 65535) return err.throwf(.IllegalArgumentException, "port out of range:{d}", .{port_l});
    const ms = try msArg(args[2]);
    const list = getAddressList(gpa, host, @intCast(port_l)) catch
        return err.throwf(.UnknownHostException, "{s}", .{host});
    defer list.deinit();
    var order: [64]Address = undefined;
    var n: usize = 0;
    for (list.addrs) |a| if (a.any.family == posix.AF.INET and n < order.len) {
        order[n] = a;
        n += 1;
    };
    for (list.addrs) |a| if (a.any.family != posix.AF.INET and n < order.len) {
        order[n] = a;
        n += 1;
    };
    if (n == 0) return err.throwf(.UnknownHostException, "{s}", .{host});
    var refused = false;
    for (order[0..n]) |a| {
        const fd = sys.socket(a.any.family, posix.SOCK.STREAM | posix.SOCK.CLOEXEC | posix.SOCK.NONBLOCK, posix.IPPROTO.TCP) catch continue;
        sys.connect(fd, &a.any, a.getOsSockLen()) catch |e| switch (e) {
            error.WouldBlock, error.ConnectionPending => {
                if (!(try waitFd(fd, posix.POLL.OUT, ms))) {
                    @import("rt.zig").closeFd(fd);
                    return err.throwf(.SocketTimeoutException, "Connect timed out", .{});
                }
                sys.getsockoptError(fd) catch |e2| {
                    @import("rt.zig").closeFd(fd);
                    if (e2 == error.ConnectionRefused) refused = true;
                    continue;
                };
            },
            error.ConnectionRefused => {
                sys.close(fd);
                refused = true;
                continue;
            },
            else => {
                sys.close(fd);
                continue;
            },
        };
        // Blocking from here: reads and writes wait, with timeouts by poll.
        const fl = sys.fcntl(fd, posix.F.GETFL, 0) catch 0;
        _ = sys.fcntl(fd, posix.F.SETFL, fl & ~@as(usize, 1 << @bitOffsetOf(posix.O, "NONBLOCK"))) catch {};
        return num.makeLong(fd);
    }
    if (refused) return err.throwf(.ConnectException, "Connection refused", .{});
    return err.throwf(.ConnectException, "Network is unreachable", .{});
}

/// (sock-read* fd max timeout-ms) -> up to max bytes as a byte[], nil at
/// end of stream; SocketTimeoutException when nothing came in time.
fn sockRead(args: []Value) E!Value {
    try arity(args, 3, "sock-read*");
    const fd = try fdArg(args[0]);
    const max: usize = @intCast(@max(1, @min(try num.toLong(args[1]), 1 << 20)));
    const ms = try msArg(args[2]);
    const rt = @import("rt.zig");
    const gen = rt.fdGen(fd);
    var buf: [1 << 16]u8 = undefined;
    const r = try @import("lib_fiber.zig").parkRead(fd, buf[0..@min(max, buf.len)], ms);
    if (rt.fdGen(fd) != gen) return err.throwf(.SocketException, "Socket closed", .{});
    return switch (r) {
        .timeout => err.throwf(.SocketTimeoutException, "Read timed out", .{}),
        .ok => |got| if (got == 0) .nil else lib_str.byteArray(buf[0..got]),
        .err => |e| switch (e) {
            .CONNRESET => err.throwf(.SocketException, "Connection reset", .{}),
            .BADF, .INVAL => err.throwf(.SocketException, "Socket closed", .{}),
            else => err.throwf(.SocketException, "{s}", .{@tagName(e)}),
        },
    };
}

/// (sock-write* fd bytes) -> nil once all are written.
fn sockWrite(args: []Value) E!Value {
    try arity(args, 2, "sock-write*");
    @import("lib_proc.zig").ignoreSigpipe();
    const fd = try fdArg(args[0]);
    const bytes = try lib_str.bytesArg(args[1]);
    const rt = @import("rt.zig");
    const gen = rt.fdGen(fd);
    var off: usize = 0;
    var tries: u32 = 0;
    while (off < bytes.len and tries < 1 << 20) : (tries += 1) {
        const r = try @import("lib_fiber.zig").parkWrite(fd, bytes[off..], -1);
        if (rt.fdGen(fd) != gen) return err.throwf(.SocketException, "Socket closed", .{});
        switch (r) {
            .ok => |k| off += k,
            .timeout => continue,
            .err => |e| switch (e) {
                .AGAIN => continue,
                .PIPE => return err.throwf(.SocketException, "Broken pipe", .{}),
                .CONNRESET => return err.throwf(.SocketException, "Connection reset", .{}),
                .BADF, .INVAL => return err.throwf(.SocketException, "Socket closed", .{}),
                else => return err.throwf(.SocketException, "{s}", .{@tagName(e)}),
            },
        }
    }
    return .nil;
}

fn sockClose(args: []Value) E!Value {
    try arity(args, 1, "sock-close*");
    @import("rt.zig").closeFd(try fdArg(args[0]));
    return .nil;
}

/// (sock-connect-unix* path) -> a descriptor connected to the Unix domain
/// socket at path, blocking; SocketException when nothing listens there.
fn sockConnectUnix(args: []Value) E!Value {
    try arity(args, 1, "sock-connect-unix*");
    try @import("lib_sim.zig").guardSyscall("sock-connect-unix*");
    const path = try strArg(args[0], "path");
    const addr = Address.initUnix(path) catch return err.throwf(.SocketException, "Unix domain path too long", .{});
    const fd = sys.socket(posix.AF.UNIX, posix.SOCK.STREAM | posix.SOCK.CLOEXEC, 0) catch
        return err.throwf(.SocketException, "socket failed", .{});
    errdefer sys.close(fd);
    sys.connect(fd, &addr.any, addr.getOsSockLen()) catch |e| return err.throwf(.SocketException, "{s}", .{switch (e) {
        error.FileNotFound => "No such file or directory",
        error.ConnectionRefused => "Connection refused",
        error.AccessDenied, error.PermissionDenied => "Permission denied",
        else => @errorName(e),
    }});
    return num.makeLong(fd);
}

/// (sock-listen-unix* path backlog) -> a descriptor listening on a Unix
/// domain socket made at path; BindException when path exists, as Java's.
fn sockListenUnix(args: []Value) E!Value {
    try arity(args, 2, "sock-listen-unix*");
    try @import("lib_sim.zig").guardSyscall("sock-listen-unix*");
    const path = try strArg(args[0], "path");
    const addr = Address.initUnix(path) catch return err.throwf(.SocketException, "Unix domain path too long", .{});
    const fd = sys.socket(posix.AF.UNIX, posix.SOCK.STREAM | posix.SOCK.CLOEXEC, 0) catch
        return err.throwf(.SocketException, "socket failed", .{});
    errdefer sys.close(fd);
    sys.bind(fd, &addr.any, addr.getOsSockLen()) catch |e| switch (e) {
        error.AddressInUse => return err.throwf(.BindException, "Address already in use", .{}),
        else => return err.throwf(.SocketException, "{s}", .{@errorName(e)}),
    };
    const backlog: u31 = @intCast(@max(1, @min(try num.toLong(args[1]), 4096)));
    sys.listen(fd, backlog) catch return err.throwf(.SocketException, "listen failed", .{});
    return num.makeLong(fd);
}

/// (sock-listen* host port backlog) -> a listening descriptor, with
/// SO_REUSEADDR as Java's ServerSocket sets it.
fn sockListen(args: []Value) E!Value {
    try arity(args, 3, "sock-listen*");
    try @import("lib_sim.zig").guardSyscall("sock-listen*");
    const host = try strArg(args[0], "host");
    const port_l = try num.toLong(args[1]);
    if (port_l < 0 or port_l > 65535) return err.throwf(.IllegalArgumentException, "Port value out of range: {d}", .{port_l});
    const addr = Address.parseIp(host, @intCast(port_l)) catch return err.throwf(.SocketException, "Unresolved address", .{});
    const fd = sys.socket(addr.any.family, posix.SOCK.STREAM | posix.SOCK.CLOEXEC, posix.IPPROTO.TCP) catch
        return err.throwf(.SocketException, "socket failed", .{});
    errdefer sys.close(fd);
    posix.setsockopt(fd, posix.SOL.SOCKET, posix.SO.REUSEADDR, &std.mem.toBytes(@as(c_int, 1))) catch {};
    sys.bind(fd, &addr.any, addr.getOsSockLen()) catch |e| switch (e) {
        error.AddressInUse => return err.throwf(.BindException, "Address already in use", .{}),
        else => return err.throwf(.SocketException, "{s}", .{@errorName(e)}),
    };
    const backlog: u31 = @intCast(@max(1, @min(try num.toLong(args[2]), 4096)));
    sys.listen(fd, backlog) catch return err.throwf(.SocketException, "listen failed", .{});
    return num.makeLong(fd);
}

/// (sock-port* fd local?) -> the local or remote port.
fn sockPort(args: []Value) E!Value {
    try arity(args, 2, "sock-port*");
    const fd = try fdArg(args[0]);
    var sa: posix.sockaddr.storage = undefined;
    var len: posix.socklen_t = @sizeOf(posix.sockaddr.storage);
    const p: *posix.sockaddr = @ptrCast(&sa);
    if (args[1].truthy()) {
        sys.getsockname(fd, p, &len) catch return num.makeLong(-1);
    } else {
        posix.getpeername(fd, p, &len) catch return num.makeLong(-1);
    }
    const a = Address.initPosix(@alignCast(p));
    return num.makeLong(a.getPort());
}

/// (sock-accept* fd timeout-ms) -> a connected descriptor, or nil when
/// none came in time (timeout 0 waits).
fn sockAccept(args: []Value) E!Value {
    try arity(args, 2, "sock-accept*");
    const fd = try fdArg(args[0]);
    const ms = try msArg(args[1]);
    const linux = std.os.linux;
    // The listening socket does not block: two fibers can wait on it (a
    // watch and an accept loop) and wake for one connection, and the one
    // that comes second must wait again, not block every fiber in accept.
    if (sys.fcntl(fd, posix.F.GETFL, 0)) |fl| {
        _ = sys.fcntl(fd, posix.F.SETFL, fl | @as(usize, 1 << @bitOffsetOf(posix.O, "NONBLOCK"))) catch {};
    } else |_| {}
    const deadline: i64 = if (ms < 0) -1 else sys.milliTimestamp() + ms;
    while (true) {
        const left: i32 = if (deadline < 0) -1 else @intCast(@max(1, deadline - sys.milliTimestamp()));
        if (!(try waitFd(fd, posix.POLL.IN, left))) return .nil;
        // Raw accept4: std's posix.accept treats EBADF and EINVAL as
        // unreachable, and they are what a ServerSocket closed while waiting
        // gives, which Java reports as a SocketException.
        const rc = linux.accept4(fd, null, null, posix.SOCK.CLOEXEC);
        switch (linux.errno(rc)) {
            .SUCCESS => return num.makeLong(@as(i64, @intCast(rc))),
            .AGAIN, .INTR, .CONNABORTED, .PROTO => {
                if (deadline >= 0 and sys.milliTimestamp() >= deadline) return .nil;
            },
            .BADF, .INVAL, .NOTSOCK => return err.throwf(.SocketException, "Socket closed", .{}),
            else => |e| return err.throwf(.SocketException, "accept failed: {s}", .{@tagName(e)}),
        }
    }
}

/// (sock-ready* fd read? timeout-ms) -> whether fd is ready, for Selector.
fn sockReady(args: []Value) E!Value {
    try arity(args, 3, "sock-ready*");
    const fd = try fdArg(args[0]);
    const ms: i32 = @intCast(@max(-1, @min(try num.toLong(args[2]), std.math.maxInt(i32))));
    return Value.bool_(try waitFd(fd, if (args[1].truthy()) posix.POLL.IN else posix.POLL.OUT, ms));
}

/// (tls-handshake* host port) -> true once a TLS handshake with host
/// verified its certificate: SSLSocket.startHandshake. The connection
/// goes to the client's pool, as HttpClient's would.
fn tlsHandshake(args: []Value) E!Value {
    try arity(args, 2, "tls-handshake*");
    const port = try num.toLong(args[1]);
    if (port < 0 or port > 65535) return err.throwf(.IllegalArgumentException, "port out of range:{d}", .{port});
    const Job = struct {
        host_buf: [256]u8 = undefined,
        url_buf: [512]u8 = undefined,
        host: []const u8 = "",
        uri: std.Uri = undefined,
        fail: ?anyerror = null,
        fn run(j: *@This()) void {
            const c = theClient();
            const conn = connect(c, j.uri, j.host) catch |e| {
                j.fail = e;
                return;
            };
            c.connection_pool.release(conn, c.io);
        }
    };
    var j: Job = .{};
    const host = try strArg(args[0], "host");
    if (host.len > j.host_buf.len) return err.throwf(.IllegalArgumentException, "host too long", .{});
    @memcpy(j.host_buf[0..host.len], host);
    j.host = j.host_buf[0..host.len];
    const url = std.fmt.bufPrint(&j.url_buf, "https://{s}:{d}/", .{ j.host, port }) catch return err.throwf(.IllegalArgumentException, "host too long", .{});
    j.uri = std.Uri.parse(url) catch return err.throwf(.IllegalArgumentException, "invalid host: {s}", .{j.host});
    try offThread(Job.run, &j);
    if (j.fail) |e| return netError(e, j.host);
    return .true;
}

pub const entries = [_]Entry{
    .{ .name = "tls-handshake*", .f = tlsHandshake, .internal = true },
    .{ .name = "sock-connect*", .f = sockConnect, .internal = true },
    .{ .name = "sock-read*", .f = sockRead, .internal = true },
    .{ .name = "sock-write*", .f = sockWrite, .internal = true },
    .{ .name = "sock-close*", .f = sockClose, .internal = true },
    .{ .name = "sock-listen*", .f = sockListen, .internal = true },
    .{ .name = "sock-listen-unix*", .f = sockListenUnix, .internal = true },
    .{ .name = "sock-connect-unix*", .f = sockConnectUnix, .internal = true },
    .{ .name = "sock-port*", .f = sockPort, .internal = true },
    .{ .name = "sock-accept*", .f = sockAccept, .internal = true },
    .{ .name = "sock-ready*", .f = sockReady, .internal = true },
    .{ .name = "http-send*", .f = httpSend, .internal = true },
    .{ .name = "net-resolve*", .f = resolve, .internal = true },
    .{ .name = "net-hostname*", .f = hostname, .internal = true },
};
