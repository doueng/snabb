// The part of the internet the corpus names, on 127.0.0.1:443 inside run.sh's
// own network: cases mined from bb's test suite call these hosts, and the real
// ones change, throttle and go down (badssl.com's TLS did on 22 Dec 2026).
// It is the name server too, and knows no name: silence would leave a
// resolver waiting out its timeout, where the real one says NXDOMAIN.
import { createSocket } from 'node:dgram';
import { createServer } from 'node:https';
import { readFileSync, writeFileSync } from 'node:fs';
import { createSecureContext } from 'node:tls';

const pem = (name) => ({
  cert: readFileSync(new URL(`certs/${name}.pem`, import.meta.url)),
  key: readFileSync(new URL(`certs/${name}.key`, import.meta.url)),
});
const badssl = Object.fromEntries(['expired', 'self-signed', 'untrusted-root']
  .map((name) => [`${name}.badssl.com`, createSecureContext(pem(name))]));

const text = (body) => [200, { 'content-type': 'text/plain' }, body];
const json = (value, headers = {}) => [200, { 'content-type': 'application/json', ...headers }, JSON.stringify(value)];

function answer(req, body) {
  const host = (req.headers.host ?? '').replace(/:\d+$/, '').toLowerCase();
  const url = new URL(req.url ?? '/', 'https://localhost');
  const charset = /charset=([\w-]+)/i.exec(req.headers['content-type'] ?? '')?.[1] ?? 'utf-8';
  switch (`${req.method} ${host}${url.pathname}`) {
    case 'GET www.clojure.org/': return text('Clojure');
    case 'GET raw.githubusercontent.com/babashka/babashka/master/README.md': return text('# babashka');
    case 'GET www.postman-echo.com/get':
      return json({ args: Object.fromEntries(url.searchParams) }, { 'set-cookie': 'sails.sid=s; Path=/; HttpOnly' });
    case 'POST www.postman-echo.com/post':
      // Java's UTF-16 encoder writes big-endian after a byte-order mark.
      return json({ data: new TextDecoder(/^utf-16$/i.test(charset) ? 'utf-16be' : charset).decode(body) });
    case 'GET www.postman-echo.com/basic-auth':
      return req.headers.authorization === `Basic ${btoa('postman:password')}`
        ? json({ authenticated: true })
        : [401, { 'www-authenticate': 'Basic realm="Users"' }, 'Unauthorized'];
    default: return badssl[host] ? text('ok') : [404, {}, `internet.mjs has no ${req.method} ${host}${url.pathname}`];
  }
}

createServer({ ...pem('site'), SNICallback: (host, done) => done(null, badssl[host]) }, (req, res) => {
  const chunks = [];
  req.on('data', (chunk) => chunks.push(chunk));
  req.on('end', () => {
    const [status, headers, body] = answer(req, Buffer.concat(chunks));
    res.writeHead(status, headers).end(body);
  });
}).listen(443, '127.0.0.1', () => {
  const dns = createSocket('udp4');
  dns.on('message', (query, from) => {
    if (query.length < 12) return;
    const nul = query.indexOf(0, 12);
    const qend = nul >= 0 && nul + 5 <= query.length ? nul + 5 : -1;
    const qdcount = qend > 0 ? 1 : 0;
    const header = Buffer.from([query[0], query[1], 0x81, 0x83, 0, qdcount, 0, 0, 0, 0, 0, 0]);
    const reply = qend > 0 ? Buffer.concat([header, query.subarray(12, qend)]) : header;
    dns.send(reply, from.port, from.address);
  });
  dns.bind(53, '127.0.0.1', () => writeFileSync(process.argv[2], 'ready\n'));
});
