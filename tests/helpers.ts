import { test as base, expect, Page } from '@playwright/test';

// Test user credentials (seeded by the test setup script)
export const TEST_USER = {
  email: 'test@example.com',
  password: 'testpass123',
};

// Admin credentials (from ADMIN_EMAIL/ADMIN_PASSWORD env)
export const ADMIN_USER = {
  email: process.env.ADMIN_EMAIL || 'admin@example.com',
  password: process.env.ADMIN_PASSWORD || 'admin',
};

export const test = base.extend<{ authPage: Page }>({
  authPage: async ({ page }, use) => {
    // Helper: register and verify a test user
    await page.goto('/register');
    await page.fill('#email', TEST_USER.email);
    await page.fill('#password', TEST_USER.password);
    await page.click('button[type="submit"]');
    // Should see verification link
    await expect(page.locator('text=Check your email')).toBeVisible();
    // Click the verification link
    const verifyLink = page.locator('a[href^="/verify/"]').first();
    await verifyLink.click();
    await expect(page.locator('text=Email Verified!')).toBeVisible();
    // Now log in
    await page.goto('/login');
    await page.fill('#email', TEST_USER.email);
    await page.fill('#password', TEST_USER.password);
    await page.click('button[type="submit"]');
    await use(page);
  },
});

export { expect };
