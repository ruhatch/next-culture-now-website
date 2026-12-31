import { test, expect } from './helpers';

test.describe('Authentication', () => {
  test('register shows verification link', async ({ page }) => {
    await page.goto('/register');
    await page.fill('#email', `test-${Date.now()}@example.com`);
    await page.fill('#password', 'testpass123');
    await page.click('button[type="submit"]');
    await expect(page.locator('text=Check your email')).toBeVisible();
    await expect(page.locator('a[href^="/verify/"]')).toBeVisible();
  });

  test('login with invalid credentials shows error', async ({ page }) => {
    await page.goto('/login');
    await page.fill('#email', 'nonexistent@example.com');
    await page.fill('#password', 'wrongpass');
    await page.click('button[type="submit"]');
    // Error message should appear via htmx swap
    await expect(page.locator('#error-message')).toContainText('Invalid email or password');
  });

  test('full register → verify → login flow', async ({ page }) => {
    const email = `flow-${Date.now()}@example.com`;
    const password = 'testpass123';

    // Register
    await page.goto('/register');
    await page.fill('#email', email);
    await page.fill('#password', password);
    await page.click('button[type="submit"]');
    await expect(page.locator('text=Check your email')).toBeVisible();

    // Verify email
    await page.locator('a[href^="/verify/"]').first().click();
    await expect(page.locator('text=Email Verified!')).toBeVisible();

    // Login
    await page.goto('/login');
    await page.fill('#email', email);
    await page.fill('#password', password);
    await page.click('button[type="submit"]');
    // Should redirect to home
    await expect(page).toHaveURL('/');
    // Nav should show user email
    await expect(page.locator('text=' + email)).toBeVisible();
  });

  test('unverified login is blocked and shows resend link', async ({ page }) => {
    const email = `unverified-${Date.now()}@example.com`;
    const password = 'testpass123';

    // Register but don't verify
    await page.goto('/register');
    await page.fill('#email', email);
    await page.fill('#password', password);
    await page.click('button[type="submit"]');
    await expect(page.locator('text=Check your email')).toBeVisible();

    // Try to login without verifying
    await page.goto('/login');
    await page.fill('#email', email);
    await page.fill('#password', password);
    await page.click('button[type="submit"]');
    // Should see verification required message
    await expect(page.locator('#error-message')).toContainText('verify your email');
  });
});
