import * as http from 'node:http';
import type { AddressInfo } from 'node:net';
import { gzipSync } from 'node:zlib';
import { blake } from 'libcardano';
import type { AppConfig } from '../config/config';
import { ProxyService } from './proxy.service';

const hash = (body: Buffer) => blake.hash32(body).toString('hex');

describe('ProxyService.fetch body hash (§9.2)', () => {
  // Bytes that decoding to text, or parsing and writing again, would change.
  const DOCUMENTS: Record<string, { type: string; body: Buffer }> = {
    text: { type: 'text/plain', body: Buffer.from('We, the "Cardano" community\r\n\tdo ordain — \\o/\n') },
    json: { type: 'application/json', body: Buffer.from('{ "b": 1.0,\n  "a": "\\u00e9" }\n') },
    bom: { type: 'text/plain', body: Buffer.from('\ufeffconstitution') },
    pdf: { type: 'application/pdf', body: Buffer.from([0x25, 0x50, 0x44, 0x46, 0xff, 0xfe, 0x00, 0x80]) },
  };

  let server: http.Server;
  let base: string;
  let acceptEncoding: string | undefined;
  let proxy: ProxyService;

  beforeAll(async () => {
    server = http.createServer((req, res) => {
      acceptEncoding = req.headers['accept-encoding'];
      const path = (req.url ?? '').slice(1);
      const doc = DOCUMENTS[path];
      if (doc) {
        // In two writes, so the hash covers every chunk.
        res.writeHead(200, { 'content-type': doc.type });
        res.write(doc.body.subarray(0, 3));
        setTimeout(() => res.end(doc.body.subarray(3)), 5);
      } else if (path === 'identity') {
        res.writeHead(200, { 'content-encoding': 'Identity' }).end('abc');
      } else if (path === 'gzip') {
        res.writeHead(200, { 'content-encoding': 'gzip' }).end(gzipSync('abc'));
      } else if (path === 'transfer') {
        // Not something node's server writes itself.
        const body = gzipSync('abc');
        res.socket!.write('HTTP/1.1 200 OK\r\nTransfer-Encoding: gzip, chunked\r\n\r\n');
        res.socket!.write(`${body.length.toString(16)}\r\n`);
        res.socket!.write(body);
        res.socket!.end('\r\n0\r\n\r\n');
      } else if (path === 'cut') {
        res.writeHead(200, { 'content-length': '100' });
        res.write('only the start', () => res.destroy());
      } else {
        res.writeHead(200).end();
      }
    });
    await new Promise<void>((r) => server.listen(0, '127.0.0.1', r));
    base = `http://127.0.0.1:${(server.address() as AddressInfo).port}`;
    proxy = new ProxyService({
      allowPrivateUrls: true,
      proxyTimeoutMs: 2000,
      proxyMaxBytes: 10000,
      proxyHostRewrites: new Map(),
      ipfsGatewayUrl: base,
    } as unknown as AppConfig);
  });
  afterAll(() => new Promise<void>((r) => server.close(() => r())));

  it('is the blake2b-256 of a known document', async () => {
    expect((await proxy.fetch({ url: `${base}/identity` })).bodyHash).toBe(
      'bddd813c634239723171ef3fee98579b94964e3bb1cb3e427262c8c068d52319',
    );
  });

  it.each(Object.keys(DOCUMENTS))('covers the bytes served, not the decoded data: %s', async (name) => {
    const res = await proxy.fetch({ url: `${base}/${name}` });
    expect(res.bodyHash).toBe(hash(DOCUMENTS[name].body));
  });

  it('covers a document behind ipfs://', async () => {
    expect((await proxy.fetch({ url: 'ipfs://pdf' })).bodyHash).toBe(hash(DOCUMENTS.pdf.body));
  });

  it('is null for an empty document, as data is', async () => {
    expect(await proxy.fetch({ url: `${base}/empty` })).toEqual({ status: 200, data: null, bodyHash: null });
  });

  it('asks for the document unencoded and refuses an encoded one', async () => {
    await proxy.fetch({ url: `${base}/text` });
    expect(acceptEncoding).toBe('identity');
    await expect(proxy.fetch({ url: `${base}/gzip` })).rejects.toMatchObject({ status: 502 });
    await expect(proxy.fetch({ url: `${base}/transfer` })).rejects.toMatchObject({ status: 502 });
  });

  it('refuses a document cut short', async () => {
    await expect(proxy.fetch({ url: `${base}/cut` })).rejects.toMatchObject({ status: 502 });
  });
});
