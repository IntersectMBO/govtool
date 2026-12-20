import { describe, it, expect, beforeAll, afterAll, beforeEach } from 'vitest';
import request from 'supertest';
import { Server } from 'http';
import { server as appServer } from '../src/index';
import { prisma } from '../src/config/db';
import { blake2b } from 'libcardano'; // Import blake2b

let server: Server;

beforeAll(async () => {
  await prisma.$connect();
  server = appServer.listen(0);
});

afterAll(async () => {
  await new Promise<void>((resolve) => server.close(() => resolve()));
  await prisma.$disconnect();
});

beforeEach(async () => {
  await prisma.datastore.deleteMany({});
});

describe('PUT and GET /api/data/:identifier (hash)', () => {
  const testData = {
    body: { comment: 'This is just a test update by a non-malicious user' },
    hashAlgorithm: 'blake2b-256',
  };
  const testDataHash = blake2b.hash32(Buffer.from(JSON.stringify(testData))).toString('hex');

  it('should store data with PUT using hash as identifier and retrieve it with GET', async () => {
    // PUT request to store the data using hash as identifier
    const putResponse = await request(server)
      .put(`/api/data/${testDataHash}`)
      .send(testData)
      .set('Content-Type', 'application/json');

    expect(putResponse.status).toBe(200);
    expect(putResponse.body.message).toBe('Data stored successfully');
    expect(putResponse.body.identifier).toBe(testDataHash);
    expect(putResponse.body.hash).toBe(testDataHash);

    // GET request to retrieve the data using hash as identifier
    const getResponse = await request(server).get(`/api/data/${testDataHash}`);

    expect(getResponse.status).toBe(200);
    expect(JSON.parse(getResponse.text)).toEqual(testData);
  });

  it('should store data with PUT using filename as identifier and retrieve it with GET', async () => {
    const filename = 'test-file-123';
    const fileContent = { message: 'This is a test file content' };
    const fileContentHash = blake2b.hash32(Buffer.from(JSON.stringify(fileContent))).toString('hex');

    // PUT request to store the data using filename as identifier
    const putResponse = await request(server)
      .put(`/api/data/${filename}`)
      .send(fileContent)
      .set('Content-Type', 'application/json');

    expect(putResponse.status).toBe(200);
    expect(putResponse.body.message).toBe('Data stored successfully');
    expect(putResponse.body.identifier).toBe(filename);
    expect(putResponse.body.hash).toBe(fileContentHash);

    // GET request to retrieve the data using filename as identifier
    const getResponse = await request(server).get(`/api/data/${filename}`);

    expect(getResponse.status).toBe(200);
    expect(JSON.parse(getResponse.text)).toEqual(fileContent);

    // GET request to retrieve the data using hash as identifier
    const getResponseByHash = await request(server).get(`/api/data/${fileContentHash}`);
    expect(getResponseByHash.status).toBe(200);
    expect(JSON.parse(getResponseByHash.text)).toEqual(fileContent);
  });

  it('should store plain text data without Content-Type header and retrieve it correctly', async () => {
    const filename = 'plain-text-no-type';
    const textContent = 'This is some plain text data without a content type.';
    const textContentHash = blake2b.hash32(Buffer.from(textContent)).toString('hex');

    // PUT request without Content-Type header
    const putResponse = await request(server)
      .put(`/api/data/${filename}`)
      .send(textContent); // .set('Content-Type', ...) is omitted

    expect(putResponse.status).toBe(200);
    expect(putResponse.body.message).toBe('Data stored successfully');
    expect(putResponse.body.identifier).toBe(filename);
    expect(putResponse.body.hash).toBe(textContentHash);

    // GET request to retrieve the data
    const getResponse = await request(server).get(`/api/data/${filename}`);

    expect(getResponse.status).toBe(200);
    expect(getResponse.text).toBe(textContent); // Use .text for plain text response
    // Content-Type assertion removed as per user's clarification
  });

  it('should store JSON data with application/json Content-Type and retrieve it correctly', async () => {
    const filename = 'json-data-with-type';
    const jsonData = { key: 'value', number: 123 };
    const jsonDataString = JSON.stringify(jsonData);
    const jsonDataHash = blake2b.hash32(Buffer.from(jsonDataString)).toString('hex');

    // PUT request with application/json Content-Type
    const putResponse = await request(server)
      .put(`/api/data/${filename}`)
      .send(jsonData)
      .set('Content-Type', 'application/json');

    expect(putResponse.status).toBe(200);
    expect(putResponse.body.message).toBe('Data stored successfully');
    expect(putResponse.body.identifier).toBe(filename);
    expect(putResponse.body.hash).toBe(jsonDataHash);

    // GET request to retrieve the data
    const getResponse = await request(server).get(`/api/data/${filename}`);

    expect(getResponse.status).toBe(200);
    expect(JSON.parse(getResponse.text)).toEqual(jsonData); // Parse .text for JSON response
    // Content-Type assertion removed as per user's clarification
  });

  it('should store plain text data with text/plain Content-Type and retrieve it correctly', async () => {
    const filename = 'plain-text-with-type';
    const textContent = 'Another piece of plain text data with explicit content type.';
    const textContentHash = blake2b.hash32(Buffer.from(textContent)).toString('hex');

    // PUT request with text/plain Content-Type
    const putResponse = await request(server)
      .put(`/api/data/${filename}`)
      .send(textContent)
      .set('Content-Type', 'text/plain');

    expect(putResponse.status).toBe(200);
    expect(putResponse.body.message).toBe('Data stored successfully');
    expect(putResponse.body.identifier).toBe(filename);
    expect(putResponse.body.hash).toBe(textContentHash);

    // GET request to retrieve the data
    const getResponse = await request(server).get(`/api/data/${filename}`);

    expect(getResponse.status).toBe(200);
    expect(getResponse.text).toBe(textContent); // Use .text for plain text response
    // Content-Type assertion removed as per user's clarification
  });
});

describe('/api/data entries are write-once', () => {
  it('accepts the same content again under the same name', async () => {
    const first = await request(server).put('/api/data/same-twice').send('one').set('Content-Type', 'text/plain');
    const second = await request(server).put('/api/data/same-twice').send('one').set('Content-Type', 'text/plain');
    expect(first.status).toBe(200);
    expect(second.status).toBe(200);
  });

  it('refuses different content under a name that is taken', async () => {
    await request(server).put('/api/data/taken').send('original').set('Content-Type', 'text/plain');
    const overwrite = await request(server).put('/api/data/taken').send('replacement').set('Content-Type', 'text/plain');
    expect(overwrite.status).toBe(409);
    const getResponse = await request(server).get('/api/data/taken');
    expect(getResponse.text).toBe('original');
  });

  it('refuses the same content under a second name', async () => {
    await request(server).put('/api/data/name-a').send('shared').set('Content-Type', 'text/plain');
    const second = await request(server).put('/api/data/name-b').send('shared').set('Content-Type', 'text/plain');
    expect(second.status).toBe(409);
    expect(second.body.identifier).toBe('name-a');
  });

  it('accepts a hash upload of content already stored under a name', async () => {
    const content = 'stored by name first';
    const hash = blake2b.hash32(Buffer.from(content)).toString('hex');
    await request(server).put('/api/data/by-name').send(content).set('Content-Type', 'text/plain');
    const byHash = await request(server).put(`/api/data/${hash}`).send(content).set('Content-Type', 'text/plain');
    expect(byHash.status).toBe(200);
    expect(byHash.body.identifier).toBe('by-name');
  });

  it('accepts the same bytes again for a row stored without a hash', async () => {
    await prisma.datastore.create({ data: { name: 'legacy', value: Buffer.from('L'), hash: null } });
    const same = await request(server).put('/api/data/legacy').send('L').set('Content-Type', 'text/plain');
    expect(same.status).toBe(200);
    const other = await request(server).put('/api/data/legacy').send('M').set('Content-Type', 'text/plain');
    expect(other.status).toBe(409);
  });

  it('has no delete', async () => {
    await request(server).put('/api/data/kept').send('kept').set('Content-Type', 'text/plain');
    const del = await request(server).delete('/api/data/kept');
    expect(del.status).toBe(404);
    const getResponse = await request(server).get('/api/data/kept');
    expect(getResponse.status).toBe(200);
  });
});

describe('GET /api/data response headers', () => {
  it('serves JSON as application/json and other text as text/plain', async () => {
    await request(server).put('/api/data/json-doc').send({ a: 1 }).set('Content-Type', 'application/json');
    await request(server).put('/api/data/html-doc').send('<b>text</b>').set('Content-Type', 'text/plain');

    const json = await request(server).get('/api/data/json-doc');
    expect(json.headers['content-type']).toBe('application/json; charset=utf-8');

    const text = await request(server).get('/api/data/html-doc');
    expect(text.headers['content-type']).toBe('text/plain; charset=utf-8');
    expect(text.headers['x-content-type-options']).toBe('nosniff');
    expect(text.headers['content-security-policy']).toBe("default-src 'none'; sandbox");
    expect(text.text).toBe('<b>text</b>');
  });
});
