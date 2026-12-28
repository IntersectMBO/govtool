const { test, before, after } = require('node:test');
const assert = require('node:assert/strict');
const { once } = require('node:events');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');

let server;
let base;
let dataDir;

before(async () => {
    dataDir = fs.mkdtempSync(path.join(os.tmpdir(), 'test-metadata-data-'));
    process.env.DATA_DIR = dataDir;
    process.env.IPFS_DIR = path.join(dataDir, 'ipfs');
    const app = require('../index');
    server = app.listen(0, '127.0.0.1');
    await once(server, 'listening');
    base = `http://127.0.0.1:${server.address().port}/data`;
});

after(() => {
    server.close();
    fs.rmSync(dataDir, { recursive: true, force: true });
});

test('GET returns 404 without logging a missing file', async (t) => {
    const log = t.mock.method(console, 'error', () => {});
    const response = await fetch(`${base}/missing`);
    assert.equal(response.status, 404);
    assert.deepEqual(await response.json(), { message: 'File not found' });
    assert.equal(log.mock.callCount(), 0);
});

test('GET still logs other read errors', async (t) => {
    const error = Object.assign(new Error('Permission denied'), { code: 'EACCES' });
    t.mock.method(fs, 'readFile', (file, encoding, callback) => callback(error));
    const log = t.mock.method(console, 'error', () => {});
    const response = await fetch(`${base}/unreadable`);
    assert.equal(response.status, 404);
    assert.deepEqual(await response.json(), { message: 'File not found' });
    assert.equal(log.mock.callCount(), 1);
    assert.equal(log.mock.calls[0].arguments[0], error);
});

test('GET returns the contents of an existing file', async () => {
    fs.writeFileSync(path.join(dataDir, 'existing'), 'metadata');
    const response = await fetch(`${base}/existing`);
    assert.equal(response.status, 200);
    assert.equal(await response.text(), 'metadata');
});
