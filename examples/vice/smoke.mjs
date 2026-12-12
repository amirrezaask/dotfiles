import { chromium } from "playwright";
import assert from "node:assert/strict";
const browser = await chromium.launch({ channel: "chrome" });
try {
  const page = await browser.newPage({ offline: true });
  const errors = [];
  page.on("pageerror", (err) => errors.push(err));
  await page.goto(new URL("./dist/index.html", import.meta.url).href);
  page.setDefaultTimeout(3000);
  const click = (name) =>
    page.getByRole("button", { name, exact: true }).first().click();
  const choose = (name) => page.locator("select").first().selectOption(name);
  await click("Choose Ryde");
  await click("XL Ryde");
  await click("Book Ryde ($260)");
  await click("Cancel Ryde");
  await click("Finish · Upper body");
  await click("Undo workout");
  await click("WhatUp");
  await page.getByPlaceholder("Message").fill("See you there");
  await click("Send");
  await page.getByText("See you there").waitFor();
  await click("Home screen");
  for (const name of await page
    .locator("select")
    .first()
    .locator("option")
    .allTextContents()) {
    await choose(name);
    assert.ok(await page.locator(".screen").first().innerText());
  }
  await page.getByRole("switch").click();
  await click("Lucia");
  await page.getByText("Lucia", { exact: true }).last().waitFor();
  await click("Theme CSS");
  const download = page.waitForEvent("download");
  await page.getByText("Download CSS").click();
  assert.equal((await download).suggestedFilename(), "tokens.css");
  await click("Close");
  for (const width of [320, 390, 768, 920, 1440]) {
    await page.setViewportSize({ width, height: 844 });
    assert(
      await page.evaluate(
        () => document.documentElement.scrollWidth <= innerWidth,
      ),
    );
  }
  await page.setViewportSize({ width: 390, height: 844 });
  await click("BuckMe");
  await click("Save $50");
  await page.getByText("$1200").waitFor();
  assert.deepEqual(errors, []);
} finally {
  await browser.close();
}
