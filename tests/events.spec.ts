import { test, expect } from './helpers';

test.describe('Event browsing', () => {
  test('home page loads and shows events', async ({ page }) => {
    await page.goto('/');
    await expect(page.locator('h1')).toContainText('Next Culture Now');
    // Events should be visible (seeded data)
    await expect(page.locator('text=Yin Yoga')).toBeVisible();
  });

  test('events list page shows all events', async ({ page }) => {
    await page.goto('/events');
    await expect(page.locator('h1')).toContainText('All Events');
    await expect(page.locator('text=Yin Yoga')).toBeVisible();
    await expect(page.locator('text=Men\'s Vinyasa Yoga')).toBeVisible();
  });

  test('clicking an event navigates to detail page', async ({ page }) => {
    await page.goto('/events');
    await page.click('text=Yin Yoga');
    await expect(page).toHaveURL(/\/events\/\d+/);
    await expect(page.locator('h1')).toContainText('Yin Yoga');
    await expect(page.locator('text=Sign Up')).toBeVisible();
  });

  test('yoga page filters by category', async ({ page }) => {
    await page.goto('/yoga');
    await expect(page.locator('h1')).toContainText('Yoga');
    await expect(page.locator('text=Yin Yoga')).toBeVisible();
    // Should NOT show possibility management events
    await expect(page.locator('text=Feel for our children')).not.toBeVisible();
  });

  test('possibility management page filters by category', async ({ page }) => {
    await page.goto('/possibility-management');
    await expect(page.locator('h1')).toContainText('Possibility Management');
    await expect(page.locator('text=Feel for our children')).toBeVisible();
    await expect(page.locator('text=Yin Yoga')).not.toBeVisible();
  });
});
