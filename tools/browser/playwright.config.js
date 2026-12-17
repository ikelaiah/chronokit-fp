const path = require('node:path');
const { defineConfig } = require('@playwright/test');
const { site_url } = require('../../docs/versions.json');

const preview = process.env.DOCS_PREVIEW === '1';
const local = 'http://127.0.0.1:4173/';

module.exports = defineConfig({
  workers: 1,
  forbidOnly: true,
  reporter: 'list',
  retries: preview ? 0 : 2,
  timeout: 60_000,
  expect: { timeout: 10_000 },
  use: {
    baseURL: preview ? local : site_url + '/',
    browserName: 'chromium',
    viewport: { width: 1440, height: 900 },
    colorScheme: 'light',
    reducedMotion: 'reduce',
    actionTimeout: 15_000,
    navigationTimeout: 30_000,
    screenshot: 'only-on-failure',
    trace: 'retain-on-failure',
  },
  webServer: preview ? {
    command: 'python -m http.server 4173 --bind 127.0.0.1',
    cwd: path.resolve(__dirname, '../../build/docs-site'),
    url: local + 'versions.json',
    stderr: 'ignore',
  } : undefined,
});
