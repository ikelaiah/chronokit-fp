const { test: base, expect } = require('@playwright/test');
const { current, versions } = require('../../docs/versions.json');

const label = version => 'v' + version + (version === current ? ' (current)' : '');
const labels = versions.map(entry => label(entry.release));
const home = current + '/index.html';
const ranges = current + '/guides/durations-and-ranges.html';

const test = base.extend({
  page: async ({ page }, use) => {
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    page.on('console', message => {
      if (message.type() === 'error') errors.push(message.text());
    });
    page.on('response', response => {
      if (response.status() >= 400) errors.push(response.status() + ' ' + response.url());
    });
    await use(page);
    expect(errors, 'Browser errors and unsuccessful responses').toEqual([]);
  },
});

test('the root opens the current manual and every edition preserves Getting Started', async ({ page }) => {
  test.setTimeout(120_000);
  await page.goto('./');
  await page.waitForURL(home);
  const selector = page.getByRole('combobox', { name: 'Documentation version' });
  await expect(selector.locator('option:checked')).toHaveText(label(current));
  await page.getByRole('link', { name: 'Get started', exact: true }).click();
  await page.waitForURL(current + '/Getting-Started.html');

  // This page is shared by every edition, including those with legacy landing pages.
  const historical = versions.filter(entry => entry.release !== current);
  for (const { release } of [...historical, { release: current }]) {
    await test.step('Switch to ' + release, async () => {
      await selector.selectOption({ label: label(release) });
      await page.waitForURL(release + '/Getting-Started.html');
      await expect(page.locator('meta[name="chronokit-release"]')).toHaveAttribute('content', release);
      await expect(selector.locator('option')).toHaveText(labels);
      await expect(selector.locator('option:checked')).toHaveText(label(release));
      await expect(page.locator('main h1')).toBeVisible();
    });
  }
});

test('sidebar, section links, next, previous and breadcrumbs navigate the current edition', async ({ page }) => {
  await page.goto(home);
  const sidebar = page.locator('.sidebar');
  await sidebar.getByRole('link', { name: 'Durations & Ranges' }).click();
  await expect(page).toHaveURL(ranges);
  await expect(sidebar.locator('[aria-current="page"]')).toHaveText('Durations & Ranges');

  const section = 'Use half-open ranges for schedules';
  await page.locator('.toc').getByText(section).click();
  await expect(page.locator('h2:target')).toContainText(section);
  await expect(page.locator('h2:target')).toBeInViewport();

  await page.locator('.page-next').click();
  await expect(page).toHaveURL(current + '/Business-Calendars.html');
  await page.locator('.page-previous').click();
  await expect(page).toHaveURL(ranges);
  await page.getByRole('navigation', { name: 'Breadcrumb' }).getByText('Guides').click();
  await expect(page).toHaveURL(current + '/guides/date-time-arithmetic.html');
  await page.locator('.brand').click();
  await expect(page).toHaveURL(home);
});

test('keyboard search dismisses empty results and opens the exact API method', async ({ page }) => {
  await page.goto(ranges);
  const search = page.getByRole('searchbox');
  const results = page.getByRole('region', { name: 'Search results' });
  await page.keyboard.press('/');
  await expect(search).toBeFocused();
  await search.fill('NoSuchChronoKitMethod');
  await expect(results).toContainText('No pages match');
  await search.press('Escape');
  await expect(search).toHaveAttribute('aria-expanded', 'false');
  await expect(results).toBeHidden();

  await page.keyboard.press('/');
  await expect(search).toBeFocused();
  await search.fill('TChronoKit.AddBusinessDays');
  await expect(results.getByRole('link').first()).toContainText('AddBusinessDays');
  await search.press('Enter');
  await expect(page).toHaveURL(current + '/API-Reference.html#addbusinessdays');
  await expect(page.locator('h3:target')).toContainText('AddBusinessDays');
  await expect(page.locator('h3:target')).toBeInViewport();
});

async function checkDiagram(page, filename) {
  const image = page.locator('main img[src$="' + filename + '"]');
  await image.scrollIntoViewIfNeeded();
  await expect(image).toBeInViewport();
  await expect(image).toHaveAttribute('alt', /\S/);
  await image.evaluate(element => element.decode());
  await expect(image).toHaveJSProperty('complete', true);
  expect(await image.evaluate(element => element.naturalWidth > 0 && element.naturalHeight > 0)).toBe(true);
  const box = await image.boundingBox();
  expect(box.x).toBeGreaterThanOrEqual(0);
  expect(box.x + box.width).toBeLessThanOrEqual(page.viewportSize().width);
}

test('mobile navigation reaches both guides and renders their diagrams', async ({ page }) => {
  await page.setViewportSize({ width: 390, height: 844 });
  await page.goto(home);
  await checkDiagram(page, 'business-deadline.svg');
  const menu = page.locator('.mobile-nav');
  await page.locator('.display-toggle').click();
  await expect(page.locator('#visual-theme')).toBeVisible();
  await page.locator('.display-toggle').click();
  await menu.locator('summary').click();
  await menu.getByRole('link', { name: 'Business Calendars' }).click();
  await expect(page).toHaveURL(current + '/Business-Calendars.html');
  await checkDiagram(page, 'business-deadline.svg');
  await menu.locator('summary').click();
  await menu.getByRole('link', { name: 'Durations & Ranges' }).click();
  await expect(page).toHaveURL(ranges);
  await checkDiagram(page, 'half-open-ranges.svg');
});

test('theme changes are visible and persist through navigation and reload', async ({ page }) => {
  await page.goto(home);
  for (const style of ['paper', 'e-ink', 'glassmorphic', 'classic']) {
    await page.locator('#visual-theme').selectOption(style);
    await expect(page.locator('html')).toHaveAttribute('data-visual-theme', style);
  }
  const body = page.locator('body');
  const light = await body.evaluate(element => getComputedStyle(element).backgroundColor);
  await page.locator('#theme-select').selectOption('dark');
  await expect(body).not.toHaveCSS('background-color', light);
  const dark = await body.evaluate(element => getComputedStyle(element).backgroundColor);
  await page.getByRole('link', { name: 'Get started', exact: true }).click();
  await expect(page).toHaveURL(current + '/Getting-Started.html');
  await expect(body).toHaveCSS('background-color', dark);
  await page.locator('#theme-select').selectOption('light');
  await page.reload();
  await expect(page.locator('html')).toHaveAttribute('data-theme', 'light');
  await expect(body).toHaveCSS('background-color', light);
});
