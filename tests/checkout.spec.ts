import { test, expect } from './helpers';

test.describe('Guest checkout flow', () => {
  test('guest can start checkout from event page', async ({ page }) => {
    await page.goto('/events');
    await page.click('text=Yin Yoga');
    // Click Sign Up
    await page.click('button:has-text("Sign Up")');
    // Should land on checkout page with guest options
    await expect(page).toHaveURL('/checkout');
    await expect(page.locator('text=Continue as guest')).toBeVisible();
    await expect(page.locator('text=Have an account?')).toBeVisible();
  });

  test('guest can buy a pass', async ({ page }) => {
    await page.goto('/events');
    await page.click('text=Yin Yoga');
    await page.click('button:has-text("Sign Up")');
    await expect(page).toHaveURL('/checkout');

    // Click "Buy a new class pass" (guest option)
    await page.click('text=Buy a new class pass');
    // Should see pass type selection
    await expect(page.locator('h1')).toContainText('Purchase a Class Pass');
    await expect(page.locator('text=5-Class Pack')).toBeVisible();
    await expect(page.locator('text=10-Class Pack')).toBeVisible();

    // Choose 5-class pack
    await page.click('text=5-Class Pack');
    // Should land on payment page (guest flow, not login)
    await expect(page).toHaveURL(/\/checkout\/guest\/buy-pass\/\d+\/5/);
    await expect(page.locator('h1')).toContainText('Payment');
    await expect(page.locator('text=Pay Now (Test)')).toBeVisible();

    // Click pay
    await page.click('text=Pay Now (Test)');
    // Should see confirmation with pass code
    await expect(page.locator('text=Payment Successful!')).toBeVisible();
    await expect(page.locator('text=Your pass code')).toBeVisible();
    // Pass code should be visible
    await expect(page.locator('text=/PASS-/')).toBeVisible();
    // Should show 4 classes remaining (5-class pack minus 1 used)
    await expect(page.locator('text=/4 classes remaining/')).toBeVisible();
  });

  test('guest enter invalid pass code shows error', async ({ page }) => {
    await page.goto('/events');
    await page.click('text=Yin Yoga');
    await page.click('button:has-text("Sign Up")');
    await expect(page).toHaveURL('/checkout');

    // Click "Use existing pass code" (guest option)
    await page.click('text=Use existing pass code');
    await expect(page.locator('h1')).toContainText('Use Pass Code');

    // Enter invalid code
    await page.fill('#pass_code', 'INVALID-CODE-123');
    await page.click('button:has-text("Use Pass")');

    // Error should appear via htmx swap
    await expect(page.locator('#error-message')).toContainText('Invalid pass code');
  });

  test('guest can book single event', async ({ page }) => {
    await page.goto('/events');
    await page.click('text=Yin Yoga');
    await page.click('button:has-text("Sign Up")');
    await expect(page).toHaveURL('/checkout');

    // Click "Book single event" (guest option)
    await page.click('text=Book single event');
    // Should land on payment page
    await expect(page.locator('h1')).toContainText('Payment');
    await expect(page.locator('text=Pay Now (Test)')).toBeVisible();

    // Click pay
    await page.click('text=Pay Now (Test)');
    // Should see confirmation (single event, no pass code)
    await expect(page.locator('text=Payment Successful!')).toBeVisible();
    await expect(page.locator('text=Single event booking confirmed')).toBeVisible();
  });
});
