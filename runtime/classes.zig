//! The Java classes and Clojure interfaces a script can name: in catch,
//! instance?, class and type. Each knows its superclass and interfaces, so
//! catch matches subclasses as the JVM does.
const std = @import("std");
const value = @import("value.zig");
const heap = @import("heap.zig");
const str = @import("str.zig");
const limits = @import("limits.zig");
const Value = value.Value;

pub const Id = enum(u16) {
    Object,
    Throwable,
    Exception,
    Error,
    RuntimeException,
    IllegalArgumentException,
    IllegalStateException,
    IllegalMonitorStateException,
    IllegalThreadStateException,
    ArithmeticException,
    ClassCastException,
    IndexOutOfBoundsException,
    ArrayIndexOutOfBoundsException,
    StringIndexOutOfBoundsException,
    NullPointerException,
    UnsupportedOperationException,
    NumberFormatException,
    StackOverflowError,
    OutOfMemoryError,
    AssertionError,
    ExceptionInfo,
    ArityException,
    IOException,
    FileNotFoundException,
    UnsupportedEncodingException,
    JsonProcessingException,
    JsonParseException,
    JsonEOFException,
    JsonGenerationException,
    StreamConstraintsException,
    UnsupportedCharsetException,
    GeneralSecurityException,
    NoSuchAlgorithmException,
    FileSystemException,
    NoSuchFileException,
    FileSystemLoopException,
    NotDirectoryException,
    AccessDeniedException,
    NotLinkException,
    FileAlreadyExistsException,
    DirectoryNotEmptyException,
    FileSystemNotFoundException,
    MissingResourceException,
    BufferOverflowException,
    BufferUnderflowException,
    ReadOnlyBufferException,
    InvalidMarkException,
    NonWritableChannelException,
    SocketException,
    EOFException,
    ZipException,
    CancelledKeyException,
    ConnectException,
    BindException,
    UnknownHostException,
    SocketTimeoutException,
    ClosedChannelException,
    SSLException,
    SSLHandshakeException,
    HttpTimeoutException,
    HttpConnectTimeoutException,
    InterruptedException,
    NoSuchElementException,
    ExecutionException,
    ClassNotFoundException,
    SecurityException,
    CompilerException,
    IllegalAccessError,
    URISyntaxException,
    MalformedURLException,
    EndOfFileException,
    UserInterruptException,
    TimeoutException,
    CancellationException,
    CompletionException,
    ThreadDeath,
    DateTimeException,
    DateTimeParseException,
    ZoneRulesException,
    UnsupportedTemporalTypeException,
    OverlappingFileLockException,
    CharacterCodingException,
    MalformedInputException,
    // value classes
    Number,
    Long,
    Integer,
    Byte,
    Short,
    Double,
    Float,
    Ratio,
    BigInt,
    BigInteger,
    BigDecimal,
    String,
    Character,
    Boolean,
    Symbol,
    Keyword,
    PersistentList,
    EmptyList,
    Cons,
    LazySeq,
    ChunkedCons,
    ArrayChunk,
    PersistentVector,
    MapEntry,
    PersistentArrayMap,
    PersistentHashMap,
    PersistentHashSet,
    PersistentTreeMap,
    PersistentTreeSet,
    ArraySeq,
    VectorSeq,
    StringSeq,
    LongRange,
    Fn,
    Var,
    SciVar,
    IVar,
    Namespace,
    Atom,
    Volatile,
    Delay,
    Future,
    Promise,
    Reduced,
    Class,
    Pattern,
    Matcher,
    PatternSyntaxException,
    TransientVector,
    TransientMap,
    TransientSet,
    StringBuilder,
    ObjectArray,
    LongArray,
    ByteArray,
    CharArray,
    DoubleArray,
    IntArray,
    BooleanArray,
    ShortArray,
    FloatArray,
    StringArray,
    ArrayStoreException,
    UUID,
    Date,
    NegativeArraySizeException,
    Iterate,
    Reader,
    StringReader,
    BufferedReader,
    PushbackReader,
    LineNumberingPushbackReader,
    InputStreamReader,
    FileReader,
    LineNumberReader,
    TaggedLiteral,
    ReaderConditional,
    // interfaces
    IFn,
    ISeq,
    Seqable,
    Sequential,
    IPersistentCollection,
    IPersistentMap,
    IPersistentVector,
    IPersistentSet,
    IPersistentList,
    Associative,
    Counted,
    ILookup,
    IDeref,
    IRef,
    IReference,
    IAtom,
    IAtom2,
    IBlockingDeref,
    IRecord,
    IMapEntry,
    IType,
    IObj,
    IMeta,
    IPending,
    Named,
    Indexed,
    Sorted,
    Reversible,
    Comparable,
    CharSequence,
    Map,
    Collection,
    List,
    RandomAccess,
    Set,
    Iterable,
    Runnable,
    Callable,
    Serializable,
    Supplier,
    IReduceInit,
    IKVReduce,
    IHashEq,
    IEditableCollection,
    Math,
    System,
    Integer_,
    APersistentMap,
    Writer,
    StringWriter,
    Agent,
    MultiFn,
    PersistentQueue,
    AutoCloseable,
    Closeable,
};

const Def = struct { id: Id, name: []const u8, super: ?Id, ifaces: []const Id = &.{} };

const coll_ifaces = [_]Id{ .IPersistentCollection, .Seqable, .Counted, .IObj, .IMeta, .IHashEq, .Iterable };
const seq_ifaces = [_]Id{ .ISeq, .Sequential, .IPersistentCollection, .Seqable, .IObj, .IMeta, .IHashEq, .Collection, .List, .Iterable };
const lazy_ifaces = [_]Id{ .ISeq, .Sequential, .IPersistentCollection, .Seqable, .IObj, .IMeta, .IHashEq, .IPending, .Collection, .List, .Iterable };
const vec_ifaces = [_]Id{ .IPersistentVector, .Associative, .Sequential, .IPersistentCollection, .Seqable, .Counted, .Indexed, .ILookup, .IFn, .IObj, .IMeta, .IHashEq, .Reversible, .Comparable, .List, .RandomAccess, .Collection, .Iterable, .IEditableCollection, .IReduceInit, .IKVReduce };
// Sorted maps and sets have no transients, as in Clojure.
const sorted_map_ifaces = [_]Id{ .IPersistentMap, .Associative, .IPersistentCollection, .Seqable, .Counted, .ILookup, .IFn, .IObj, .IMeta, .IHashEq, .Map, .Iterable, .IKVReduce };
const sorted_set_ifaces = [_]Id{ .IPersistentSet, .IPersistentCollection, .Seqable, .Counted, .IFn, .IObj, .IMeta, .IHashEq, .Set, .Collection, .Iterable };
const map_ifaces = sorted_map_ifaces ++ [_]Id{.IEditableCollection};
const set_ifaces = sorted_set_ifaces ++ [_]Id{.IEditableCollection};
const throw_ifaces = [_]Id{};

const defs = [_]Def{
    .{ .id = .Object, .name = "java.lang.Object", .super = null },
    .{ .id = .Throwable, .name = "java.lang.Throwable", .super = .Object },
    .{ .id = .Exception, .name = "java.lang.Exception", .super = .Throwable },
    .{ .id = .Error, .name = "java.lang.Error", .super = .Throwable },
    .{ .id = .RuntimeException, .name = "java.lang.RuntimeException", .super = .Exception },
    .{ .id = .IllegalArgumentException, .name = "java.lang.IllegalArgumentException", .super = .RuntimeException },
    .{ .id = .IllegalStateException, .name = "java.lang.IllegalStateException", .super = .RuntimeException },
    .{ .id = .IllegalMonitorStateException, .name = "java.lang.IllegalMonitorStateException", .super = .RuntimeException },
    .{ .id = .IllegalThreadStateException, .name = "java.lang.IllegalThreadStateException", .super = .IllegalArgumentException },
    .{ .id = .ArithmeticException, .name = "java.lang.ArithmeticException", .super = .RuntimeException },
    .{ .id = .ClassCastException, .name = "java.lang.ClassCastException", .super = .RuntimeException },
    .{ .id = .IndexOutOfBoundsException, .name = "java.lang.IndexOutOfBoundsException", .super = .RuntimeException },
    .{ .id = .ArrayIndexOutOfBoundsException, .name = "java.lang.ArrayIndexOutOfBoundsException", .super = .IndexOutOfBoundsException },
    .{ .id = .StringIndexOutOfBoundsException, .name = "java.lang.StringIndexOutOfBoundsException", .super = .IndexOutOfBoundsException },
    .{ .id = .NullPointerException, .name = "java.lang.NullPointerException", .super = .RuntimeException },
    .{ .id = .UnsupportedOperationException, .name = "java.lang.UnsupportedOperationException", .super = .RuntimeException },
    .{ .id = .NumberFormatException, .name = "java.lang.NumberFormatException", .super = .IllegalArgumentException },
    .{ .id = .StackOverflowError, .name = "java.lang.StackOverflowError", .super = .Error },
    .{ .id = .OutOfMemoryError, .name = "java.lang.OutOfMemoryError", .super = .Error },
    .{ .id = .AssertionError, .name = "java.lang.AssertionError", .super = .Error },
    .{ .id = .ExceptionInfo, .name = "clojure.lang.ExceptionInfo", .super = .RuntimeException },
    .{ .id = .ArityException, .name = "clojure.lang.ArityException", .super = .IllegalArgumentException },
    .{ .id = .IOException, .name = "java.io.IOException", .super = .Exception },
    .{ .id = .FileNotFoundException, .name = "java.io.FileNotFoundException", .super = .IOException },
    .{ .id = .UnsupportedEncodingException, .name = "java.io.UnsupportedEncodingException", .super = .IOException },
    .{ .id = .JsonProcessingException, .name = "com.fasterxml.jackson.core.JsonProcessingException", .super = .IOException },
    .{ .id = .JsonParseException, .name = "com.fasterxml.jackson.core.JsonParseException", .super = .JsonProcessingException },
    .{ .id = .JsonEOFException, .name = "com.fasterxml.jackson.core.io.JsonEOFException", .super = .JsonParseException },
    .{ .id = .JsonGenerationException, .name = "com.fasterxml.jackson.core.JsonGenerationException", .super = .JsonProcessingException },
    .{ .id = .StreamConstraintsException, .name = "com.fasterxml.jackson.core.exc.StreamConstraintsException", .super = .JsonProcessingException },
    .{ .id = .UnsupportedCharsetException, .name = "java.nio.charset.UnsupportedCharsetException", .super = .IllegalArgumentException },
    .{ .id = .GeneralSecurityException, .name = "java.security.GeneralSecurityException", .super = .Exception },
    .{ .id = .NoSuchAlgorithmException, .name = "java.security.NoSuchAlgorithmException", .super = .GeneralSecurityException },
    .{ .id = .FileSystemException, .name = "java.nio.file.FileSystemException", .super = .IOException },
    .{ .id = .NoSuchFileException, .name = "java.nio.file.NoSuchFileException", .super = .FileSystemException },
    .{ .id = .FileSystemLoopException, .name = "java.nio.file.FileSystemLoopException", .super = .FileSystemException },
    .{ .id = .NotDirectoryException, .name = "java.nio.file.NotDirectoryException", .super = .FileSystemException },
    .{ .id = .AccessDeniedException, .name = "java.nio.file.AccessDeniedException", .super = .FileSystemException },
    .{ .id = .NotLinkException, .name = "java.nio.file.NotLinkException", .super = .FileSystemException },
    .{ .id = .FileAlreadyExistsException, .name = "java.nio.file.FileAlreadyExistsException", .super = .FileSystemException },
    .{ .id = .DirectoryNotEmptyException, .name = "java.nio.file.DirectoryNotEmptyException", .super = .FileSystemException },
    .{ .id = .FileSystemNotFoundException, .name = "java.nio.file.FileSystemNotFoundException", .super = .RuntimeException },
    .{ .id = .MissingResourceException, .name = "java.util.MissingResourceException", .super = .RuntimeException },
    .{ .id = .BufferOverflowException, .name = "java.nio.BufferOverflowException", .super = .RuntimeException },
    .{ .id = .BufferUnderflowException, .name = "java.nio.BufferUnderflowException", .super = .RuntimeException },
    .{ .id = .ReadOnlyBufferException, .name = "java.nio.ReadOnlyBufferException", .super = .UnsupportedOperationException },
    .{ .id = .InvalidMarkException, .name = "java.nio.InvalidMarkException", .super = .IllegalStateException },
    .{ .id = .NonWritableChannelException, .name = "java.nio.channels.NonWritableChannelException", .super = .IllegalStateException },
    .{ .id = .SocketException, .name = "java.net.SocketException", .super = .IOException },
    .{ .id = .EOFException, .name = "java.io.EOFException", .super = .IOException },
    .{ .id = .ZipException, .name = "java.util.zip.ZipException", .super = .IOException },
    .{ .id = .CancelledKeyException, .name = "java.nio.channels.CancelledKeyException", .super = .IllegalStateException },
    .{ .id = .ConnectException, .name = "java.net.ConnectException", .super = .SocketException },
    .{ .id = .BindException, .name = "java.net.BindException", .super = .SocketException },
    .{ .id = .UnknownHostException, .name = "java.net.UnknownHostException", .super = .IOException },
    .{ .id = .SocketTimeoutException, .name = "java.net.SocketTimeoutException", .super = .IOException },
    .{ .id = .ClosedChannelException, .name = "java.nio.channels.ClosedChannelException", .super = .IOException },
    .{ .id = .SSLException, .name = "javax.net.ssl.SSLException", .super = .IOException },
    .{ .id = .SSLHandshakeException, .name = "javax.net.ssl.SSLHandshakeException", .super = .SSLException },
    .{ .id = .HttpTimeoutException, .name = "java.net.http.HttpTimeoutException", .super = .IOException },
    .{ .id = .HttpConnectTimeoutException, .name = "java.net.http.HttpConnectTimeoutException", .super = .HttpTimeoutException },
    .{ .id = .InterruptedException, .name = "java.lang.InterruptedException", .super = .Exception },
    .{ .id = .NoSuchElementException, .name = "java.util.NoSuchElementException", .super = .RuntimeException },
    .{ .id = .ExecutionException, .name = "java.util.concurrent.ExecutionException", .super = .Exception },
    .{ .id = .ClassNotFoundException, .name = "java.lang.ClassNotFoundException", .super = .Exception },
    .{ .id = .SecurityException, .name = "java.lang.SecurityException", .super = .RuntimeException },
    .{ .id = .CompilerException, .name = "clojure.lang.Compiler$CompilerException", .super = .RuntimeException },
    .{ .id = .IllegalAccessError, .name = "java.lang.IllegalAccessError", .super = .Error },
    .{ .id = .URISyntaxException, .name = "java.net.URISyntaxException", .super = .Exception },
    .{ .id = .MalformedURLException, .name = "java.net.MalformedURLException", .super = .IOException },
    .{ .id = .EndOfFileException, .name = "org.jline.reader.EndOfFileException", .super = .RuntimeException },
    .{ .id = .UserInterruptException, .name = "org.jline.reader.UserInterruptException", .super = .RuntimeException },
    .{ .id = .TimeoutException, .name = "java.util.concurrent.TimeoutException", .super = .Exception },
    .{ .id = .CancellationException, .name = "java.util.concurrent.CancellationException", .super = .IllegalStateException },
    .{ .id = .CompletionException, .name = "java.util.concurrent.CompletionException", .super = .RuntimeException },
    .{ .id = .ThreadDeath, .name = "java.lang.ThreadDeath", .super = .Error },
    .{ .id = .DateTimeException, .name = "java.time.DateTimeException", .super = .RuntimeException },
    .{ .id = .DateTimeParseException, .name = "java.time.format.DateTimeParseException", .super = .DateTimeException },
    .{ .id = .ZoneRulesException, .name = "java.time.zone.ZoneRulesException", .super = .DateTimeException },
    .{ .id = .UnsupportedTemporalTypeException, .name = "java.time.temporal.UnsupportedTemporalTypeException", .super = .DateTimeException },
    .{ .id = .OverlappingFileLockException, .name = "java.nio.channels.OverlappingFileLockException", .super = .IllegalStateException },
    .{ .id = .CharacterCodingException, .name = "java.nio.charset.CharacterCodingException", .super = .IOException },
    .{ .id = .MalformedInputException, .name = "java.nio.charset.MalformedInputException", .super = .CharacterCodingException },
    .{ .id = .Number, .name = "java.lang.Number", .super = .Object },
    .{ .id = .Long, .name = "java.lang.Long", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .Integer, .name = "java.lang.Integer", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .Byte, .name = "java.lang.Byte", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .Short, .name = "java.lang.Short", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .Double, .name = "java.lang.Double", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .Float, .name = "java.lang.Float", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .Ratio, .name = "clojure.lang.Ratio", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .BigInt, .name = "clojure.lang.BigInt", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .BigInteger, .name = "java.math.BigInteger", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .BigDecimal, .name = "java.math.BigDecimal", .super = .Number, .ifaces = &.{.Comparable} },
    .{ .id = .String, .name = "java.lang.String", .super = .Object, .ifaces = &.{ .CharSequence, .Comparable } },
    .{ .id = .Character, .name = "java.lang.Character", .super = .Object, .ifaces = &.{.Comparable} },
    .{ .id = .Boolean, .name = "java.lang.Boolean", .super = .Object, .ifaces = &.{.Comparable} },
    .{ .id = .Symbol, .name = "clojure.lang.Symbol", .super = .Object, .ifaces = &.{ .IFn, .IObj, .IMeta, .Named, .Comparable, .IHashEq } },
    .{ .id = .Keyword, .name = "clojure.lang.Keyword", .super = .Object, .ifaces = &.{ .IFn, .Named, .Comparable, .IHashEq } },
    .{ .id = .PersistentList, .name = "clojure.lang.PersistentList", .super = .Object, .ifaces = &(seq_ifaces ++ [_]Id{ .IPersistentList, .Counted, .IReduceInit }) },
    .{ .id = .EmptyList, .name = "clojure.lang.PersistentList$EmptyList", .super = .Object, .ifaces = &(seq_ifaces ++ [_]Id{ .IPersistentList, .Counted }) },
    .{ .id = .Cons, .name = "clojure.lang.Cons", .super = .Object, .ifaces = &seq_ifaces },
    .{ .id = .LazySeq, .name = "clojure.lang.LazySeq", .super = .Object, .ifaces = &lazy_ifaces },
    .{ .id = .ChunkedCons, .name = "clojure.lang.ChunkedCons", .super = .Object, .ifaces = &seq_ifaces },
    .{ .id = .ArrayChunk, .name = "clojure.lang.ArrayChunk", .super = .Object, .ifaces = &.{ .Indexed, .Counted } },
    .{ .id = .PersistentVector, .name = "clojure.lang.PersistentVector", .super = .Object, .ifaces = &vec_ifaces },
    .{ .id = .MapEntry, .name = "clojure.lang.MapEntry", .super = .Object, .ifaces = &(vec_ifaces ++ [_]Id{.IMapEntry}) },
    .{ .id = .PersistentArrayMap, .name = "clojure.lang.PersistentArrayMap", .super = .Object, .ifaces = &map_ifaces },
    .{ .id = .PersistentHashMap, .name = "clojure.lang.PersistentHashMap", .super = .Object, .ifaces = &map_ifaces },
    .{ .id = .PersistentHashSet, .name = "clojure.lang.PersistentHashSet", .super = .Object, .ifaces = &set_ifaces },
    .{ .id = .PersistentTreeMap, .name = "clojure.lang.PersistentTreeMap", .super = .Object, .ifaces = &(sorted_map_ifaces ++ [_]Id{ .Sorted, .Reversible }) },
    .{ .id = .PersistentTreeSet, .name = "clojure.lang.PersistentTreeSet", .super = .Object, .ifaces = &(sorted_set_ifaces ++ [_]Id{ .Sorted, .Reversible }) },
    .{ .id = .ArraySeq, .name = "clojure.lang.ArraySeq", .super = .Object, .ifaces = &(seq_ifaces ++ [_]Id{ .Counted, .IReduceInit }) },
    .{ .id = .VectorSeq, .name = "clojure.lang.PersistentVector$ChunkedSeq", .super = .Object, .ifaces = &(seq_ifaces ++ [_]Id{.Counted}) },
    .{ .id = .StringSeq, .name = "clojure.lang.StringSeq", .super = .Object, .ifaces = &(seq_ifaces ++ [_]Id{.Counted}) },
    .{ .id = .LongRange, .name = "clojure.lang.LongRange", .super = .Object, .ifaces = &(seq_ifaces ++ [_]Id{ .Counted, .IReduceInit }) },
    .{ .id = .Fn, .name = "clojure.lang.AFunction", .super = .Object, .ifaces = &.{ .IFn, .IObj, .IMeta, .Runnable, .Callable } },
    .{ .id = .Var, .name = "clojure.lang.Var", .super = .Object, .ifaces = &.{ .IFn, .IDeref, .IMeta, .IReference } },
    // bb's vars: sci.lang.Var, a clojure.lang.Var and a sci.lang.IVar.
    .{ .id = .SciVar, .name = "sci.lang.Var", .super = .Var, .ifaces = &.{ .IFn, .IDeref, .IMeta, .IVar } },
    .{ .id = .IVar, .name = "sci.lang.IVar", .super = null },
    .{ .id = .Namespace, .name = "clojure.lang.Namespace", .super = .Object, .ifaces = &.{.IMeta} },
    .{ .id = .Atom, .name = "clojure.lang.Atom", .super = .Object, .ifaces = &.{ .IDeref, .IRef, .IAtom2, .IAtom, .IMeta, .IReference } },
    .{ .id = .Volatile, .name = "clojure.lang.Volatile", .super = .Object, .ifaces = &.{.IDeref} },
    .{ .id = .Delay, .name = "clojure.lang.Delay", .super = .Object, .ifaces = &.{ .IDeref, .IPending } },
    .{ .id = .Future, .name = "clojure.core$future_call$reify__8477", .super = .Object, .ifaces = &.{ .IDeref, .IBlockingDeref, .IPending } },
    .{ .id = .Promise, .name = "clojure.core$promise$reify__8524", .super = .Object, .ifaces = &.{ .IDeref, .IBlockingDeref, .IPending, .IFn } },
    .{ .id = .Reduced, .name = "clojure.lang.Reduced", .super = .Object, .ifaces = &.{.IDeref} },
    .{ .id = .Class, .name = "java.lang.Class", .super = .Object },
    .{ .id = .Pattern, .name = "java.util.regex.Pattern", .super = .Object },
    .{ .id = .Matcher, .name = "java.util.regex.Matcher", .super = .Object },
    .{ .id = .PatternSyntaxException, .name = "java.util.regex.PatternSyntaxException", .super = .IllegalArgumentException },
    .{ .id = .TransientVector, .name = "clojure.lang.PersistentVector$TransientVector", .super = .Object, .ifaces = &.{ .Counted, .IFn } },
    .{ .id = .TransientMap, .name = "clojure.lang.PersistentArrayMap$TransientArrayMap", .super = .Object, .ifaces = &.{ .Counted, .IFn } },
    .{ .id = .TransientSet, .name = "clojure.lang.PersistentHashSet$TransientHashSet", .super = .Object, .ifaces = &.{ .Counted, .IFn } },
    .{ .id = .StringBuilder, .name = "java.lang.StringBuilder", .super = .Object, .ifaces = &.{.CharSequence} },
    .{ .id = .ObjectArray, .name = "[Ljava.lang.Object;", .super = .Object },
    .{ .id = .LongArray, .name = "[J", .super = .Object },
    .{ .id = .ByteArray, .name = "[B", .super = .Object },
    .{ .id = .CharArray, .name = "[C", .super = .Object },
    .{ .id = .DoubleArray, .name = "[D", .super = .Object },
    .{ .id = .IntArray, .name = "[I", .super = .Object },
    .{ .id = .BooleanArray, .name = "[Z", .super = .Object },
    .{ .id = .ShortArray, .name = "[S", .super = .Object },
    .{ .id = .FloatArray, .name = "[F", .super = .Object },
    .{ .id = .StringArray, .name = "[Ljava.lang.String;", .super = .Object },
    .{ .id = .ArrayStoreException, .name = "java.lang.ArrayStoreException", .super = .RuntimeException },
    .{ .id = .UUID, .name = "java.util.UUID", .super = .Object },
    .{ .id = .Date, .name = "java.util.Date", .super = .Object },
    .{ .id = .NegativeArraySizeException, .name = "java.lang.NegativeArraySizeException", .super = .RuntimeException },
    .{ .id = .Iterate, .name = "clojure.lang.Iterate", .super = .Object, .ifaces = &(seq_ifaces ++ [_]Id{ .IPending, .IReduceInit }) },
    .{ .id = .Reader, .name = "java.io.Reader", .super = .Object },
    .{ .id = .StringReader, .name = "java.io.StringReader", .super = .Reader },
    .{ .id = .BufferedReader, .name = "java.io.BufferedReader", .super = .Reader },
    .{ .id = .PushbackReader, .name = "java.io.PushbackReader", .super = .Reader },
    .{ .id = .LineNumberingPushbackReader, .name = "clojure.lang.LineNumberingPushbackReader", .super = .PushbackReader },
    .{ .id = .InputStreamReader, .name = "java.io.InputStreamReader", .super = .Reader },
    .{ .id = .FileReader, .name = "java.io.FileReader", .super = .InputStreamReader },
    .{ .id = .LineNumberReader, .name = "java.io.LineNumberReader", .super = .BufferedReader },
    .{ .id = .TaggedLiteral, .name = "clojure.lang.TaggedLiteral", .super = .Object },
    .{ .id = .ReaderConditional, .name = "clojure.lang.ReaderConditional", .super = .Object },
    .{ .id = .IFn, .name = "clojure.lang.IFn", .super = null },
    .{ .id = .ISeq, .name = "clojure.lang.ISeq", .super = null },
    .{ .id = .Seqable, .name = "clojure.lang.Seqable", .super = null },
    .{ .id = .Sequential, .name = "clojure.lang.Sequential", .super = null },
    .{ .id = .IPersistentCollection, .name = "clojure.lang.IPersistentCollection", .super = null },
    .{ .id = .IPersistentMap, .name = "clojure.lang.IPersistentMap", .super = null },
    .{ .id = .IPersistentVector, .name = "clojure.lang.IPersistentVector", .super = null },
    .{ .id = .IPersistentSet, .name = "clojure.lang.IPersistentSet", .super = null },
    .{ .id = .IPersistentList, .name = "clojure.lang.IPersistentList", .super = null },
    .{ .id = .Associative, .name = "clojure.lang.Associative", .super = null },
    .{ .id = .Counted, .name = "clojure.lang.Counted", .super = null },
    .{ .id = .ILookup, .name = "clojure.lang.ILookup", .super = null },
    .{ .id = .IDeref, .name = "clojure.lang.IDeref", .super = null },
    .{ .id = .IRef, .name = "clojure.lang.IRef", .super = null, .ifaces = &.{.IDeref} },
    .{ .id = .IReference, .name = "clojure.lang.IReference", .super = null, .ifaces = &.{.IMeta} },
    .{ .id = .IAtom, .name = "clojure.lang.IAtom", .super = null },
    .{ .id = .IAtom2, .name = "clojure.lang.IAtom2", .super = null, .ifaces = &.{.IAtom} },
    .{ .id = .IBlockingDeref, .name = "clojure.lang.IBlockingDeref", .super = null },
    .{ .id = .IRecord, .name = "clojure.lang.IRecord", .super = null },
    .{ .id = .IMapEntry, .name = "clojure.lang.IMapEntry", .super = null },
    .{ .id = .IType, .name = "clojure.lang.IType", .super = null },
    .{ .id = .IObj, .name = "clojure.lang.IObj", .super = null },
    .{ .id = .IMeta, .name = "clojure.lang.IMeta", .super = null },
    .{ .id = .IPending, .name = "clojure.lang.IPending", .super = null },
    .{ .id = .Named, .name = "clojure.lang.Named", .super = null },
    .{ .id = .Indexed, .name = "clojure.lang.Indexed", .super = null },
    .{ .id = .Sorted, .name = "clojure.lang.Sorted", .super = null },
    .{ .id = .Reversible, .name = "clojure.lang.Reversible", .super = null },
    .{ .id = .Comparable, .name = "java.lang.Comparable", .super = null },
    .{ .id = .CharSequence, .name = "java.lang.CharSequence", .super = null },
    .{ .id = .Map, .name = "java.util.Map", .super = null },
    .{ .id = .Collection, .name = "java.util.Collection", .super = null },
    .{ .id = .List, .name = "java.util.List", .super = null },
    .{ .id = .RandomAccess, .name = "java.util.RandomAccess", .super = null },
    .{ .id = .Set, .name = "java.util.Set", .super = null, .ifaces = &.{.Collection} },
    .{ .id = .Iterable, .name = "java.lang.Iterable", .super = null },
    .{ .id = .Runnable, .name = "java.lang.Runnable", .super = null },
    .{ .id = .Callable, .name = "java.util.concurrent.Callable", .super = null },
    .{ .id = .Serializable, .name = "java.io.Serializable", .super = null },
    .{ .id = .Supplier, .name = "java.util.function.Supplier", .super = null },
    .{ .id = .IReduceInit, .name = "clojure.lang.IReduceInit", .super = null },
    .{ .id = .IKVReduce, .name = "clojure.lang.IKVReduce", .super = null },
    .{ .id = .IHashEq, .name = "clojure.lang.IHashEq", .super = null },
    .{ .id = .IEditableCollection, .name = "clojure.lang.IEditableCollection", .super = null },
    .{ .id = .Math, .name = "java.lang.Math", .super = .Object },
    .{ .id = .System, .name = "java.lang.System", .super = .Object },
    .{ .id = .Integer_, .name = "java.lang.Integer", .super = .Number },
    .{ .id = .APersistentMap, .name = "clojure.lang.APersistentMap", .super = .Object, .ifaces = &map_ifaces },
    .{ .id = .Writer, .name = "java.io.Writer", .super = .Object },
    .{ .id = .StringWriter, .name = "java.io.StringWriter", .super = .Writer },
    .{ .id = .Agent, .name = "clojure.lang.Agent", .super = .Object, .ifaces = &.{ .IDeref, .IRef } },
    .{ .id = .MultiFn, .name = "clojure.lang.MultiFn", .super = .Object, .ifaces = &.{.IFn} },
    .{ .id = .PersistentQueue, .name = "clojure.lang.PersistentQueue", .super = .Object, .ifaces = &coll_ifaces },
    .{ .id = .AutoCloseable, .name = "java.lang.AutoCloseable", .super = null },
    .{ .id = .Closeable, .name = "java.io.Closeable", .super = null, .ifaces = &.{.AutoCloseable} },
};

comptime {
    std.debug.assert(defs.len == @typeInfo(Id).@"enum".field_names.len);
    for (defs, 0..) |d, i| std.debug.assert(@backingInt(d.id) == i);
}

pub var table: [defs.len]*value.Class = undefined;

pub fn get(id: Id) *value.Class {
    return table[@backingInt(id)];
}

pub fn val(id: Id) Value {
    return Value.fromObj(get(id));
}

pub fn init() !void {
    for (defs, 0..) |d, i| {
        const c = try heap.alloc(value.Class, 0);
        c.name = try str.fromBytes(d.name);
        c.super = .nil;
        c.ifaces = .nil;
        c.fields = .nil;
        c.methods = .nil;
        c.record = false;
        c.kind = 0;
        table[i] = c;
    }
    const coll = @import("coll.zig");
    for (defs, 0..) |d, i| {
        if (d.super) |s| table[i].super = val(s);
        if (d.ifaces.len > 0) {
            var vs: [64]Value = undefined;
            std.debug.assert(d.ifaces.len <= vs.len);
            for (d.ifaces, 0..) |f, k| vs[k] = val(f);
            table[i].ifaces = try coll.vectorFrom(vs[0..d.ifaces.len]);
        }
    }
}

/// Java classes written in Clojure (clj/host.clj): deftypes under their
/// Java names, made by host-class*. byName finds them after the built-ins.
pub var hosts: [limits.host_classes_max]*value.Class = undefined;
pub var host_count: u32 = 0;
/// Hashes of each host class's full and short name, beside hosts so that a
/// lookup reads no class but the one it finds: the classes sit across the
/// core image, and touching each would fault in its pages.
pub var host_full_hash: [limits.host_classes_max]u64 = undefined;
pub var host_short_hash: [limits.host_classes_max]u64 = undefined;

fn nameHash(s: []const u8) u64 {
    return std.hash.Wyhash.hash(0, s);
}

/// Add or, on reload, replace the host class of c's name.
pub fn addHost(c: *value.Class) error{TooManyHostClasses}!void {
    const name = c.name.as(value.Str).bytes();
    const fh = nameHash(name);
    for (hosts[0..host_count], 0..) |*h, i| {
        if (host_full_hash[i] == fh and std.mem.eql(u8, h.*.name.as(value.Str).bytes(), name)) {
            h.* = c;
            return;
        }
    }
    if (host_count == hosts.len) return error.TooManyHostClasses;
    hosts[host_count] = c;
    host_full_hash[host_count] = fh;
    host_short_hash[host_count] = nameHash(shortOf(name));
    host_count += 1;
}

fn shortOf(full: []const u8) []const u8 {
    const dot = std.mem.lastIndexOfScalar(u8, full, '.') orelse return full;
    return full[dot + 1 ..];
}

/// Find a class by its full name or its short name (catch Exception).
pub fn byName(name: []const u8) ?*value.Class {
    for (defs, 0..) |d, i| {
        if (std.mem.eql(u8, d.name, name)) return table[i];
    }
    const nh = nameHash(name);
    for (hosts[0..host_count], 0..) |h, i| {
        if (host_full_hash[i] == nh and std.mem.eql(u8, h.name.as(value.Str).bytes(), name)) return h;
    }
    for (defs, 0..) |d, i| {
        if (std.mem.indexOfScalar(u8, d.name, '.') == null) continue;
        if (std.mem.eql(u8, shortOf(d.name), name)) return table[i];
    }
    for (hosts[0..host_count], 0..) |h, i| {
        if (host_short_hash[i] == nh and std.mem.eql(u8, shortOf(h.name.as(value.Str).bytes()), name)) return h;
    }
    return null;
}

/// Is a a subclass of b, or b one of its interfaces, transitively?
pub fn isa(a: *value.Class, b: *value.Class) bool {
    return isaDepth(a, b, 0);
}

fn isaDepth(a: *value.Class, b: *value.Class, level: u32) bool {
    if (a == b) return true;
    // Interfaces extend interfaces; a chain deeper than this is a cycle.
    if (level > 16) return false;
    if (b == get(.Object)) return true;
    var c: ?*value.Class = a;
    var depth: u32 = 0;
    while (c) |k| : (depth += 1) {
        std.debug.assert(depth < 64);
        if (k == b) return true;
        if (k.ifaces.is(.vector)) {
            const coll = @import("coll.zig");
            var i: u32 = 0;
            const n = coll.vecCount(k.ifaces);
            while (i < n) : (i += 1) {
                const f = coll.vecNth(k.ifaces, i);
                if (f.as(value.Class) == b or isaDepth(f.as(value.Class), b, level + 1)) return true;
            }
        }
        c = if (k.super.is(.class)) k.super.as(value.Class) else null;
    }
    return false;
}
