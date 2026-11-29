import { chromium } from "playwright";
import { readFile } from "node:fs/promises";
import { createInterface } from "node:readline";

let browser, context, page;
const errors = [];

function locate(spec, parent = page) {
  const scope = spec.parent ? locate(spec.parent, parent) : parent;
  switch (spec.kind) {
    case "css": return scope.locator(spec.value);
    case "role": return scope.getByRole(spec.value, spec.name === "" ? {} : { name: spec.name, exact: spec.exact });
    case "label": return scope.getByLabel(spec.value, { exact: spec.exact });
    case "text": return scope.getByText(spec.value, { exact: spec.exact });
    default: throw new Error("Unknown locator kind");
  }
}

async function perform(command) {
  switch (command.op) {
    case "launch": {
      browser = await chromium.launch({ channel: command.channel, headless: true });
      context = await browser.newContext({ viewport: command.viewport, permissions: command.permissions });
      page = await context.newPage();
      page.setDefaultTimeout(15000);
      page.on("pageerror", error => errors.push(String(error)));
      const allowed = command.allowed_origin;
      await page.route("**/*", route => route.request().url().startsWith(allowed + "/")
        ? route.continue() : route.abort());
      return null;
    }
    case "goto": return (await page.goto(command.url, { waitUntil: command.wait_until ?? "domcontentloaded" })).status();
    case "reload": return (await page.reload({ waitUntil: command.wait_until ?? "domcontentloaded" })).status();
    case "title": return page.title();
    case "url": return page.url();
    case "evaluate": return page.evaluate(command.expression);
    case "viewport": await page.setViewportSize(command.size); return null;
    case "screenshot": await page.screenshot({ path: command.path, fullPage: true }); return null;
    case "errors": return errors;
    case "request": {
      const response = await context.request.fetch(command.url, {
        method: command.method, ...(command.method === "GET" ? {} : { form: command.form }),
        headers: command.headers, timeout: command.timeout ?? 15000,
      });
      return { status: response.status(), text: await response.text() };
    }
    case "state": {
      const element = locate(command.locator);
      const count = await element.count();
      const absent = { count: 0, visible: false, enabled: false, checked: false, text: "", value: "" };
      if (!count) return absent;
      try {
        const first = element.first();
        return {
          count, visible: await first.isVisible(), enabled: await first.isEnabled({ timeout: 1000 }),
          ...await first.evaluate(element => ({ checked: !!element.checked,
            text: element.textContent ?? "", value: element.value ?? "" }), undefined, { timeout: 1000 }),
        };
      } catch (error) {
        if (await element.count() === 0) return absent;
        throw error;
      }
    }
    case "attribute": return (await locate(command.locator).getAttribute(command.name)) ?? "";
    case "fill": await locate(command.locator).fill(command.value); return null;
    case "click": await locate(command.locator).click(); return null;
    case "check": await locate(command.locator).setChecked(command.value); return null;
    case "select": await locate(command.locator).selectOption(command.value); return null;
    case "press": await page.keyboard.press(command.value); return null;
    case "type": await page.keyboard.type(command.value); return null;
    case "upload": await locate(command.locator).setInputFiles({ name: command.name,
      mimeType: command.mime_type, buffer: Buffer.from(command.base64, "base64") }); return null;
    case "download": {
      const [download] = await Promise.all([page.waitForEvent("download"), locate(command.locator).click()]);
      return { name: download.suggestedFilename(), base64: (await readFile(await download.path())).toString("base64") };
    }
    case "navigate": {
      const [response] = await Promise.all([
        page.waitForNavigation({ waitUntil: "domcontentloaded", timeout: 15000 }),
        locate(command.locator).click(),
      ]);
      return response?.status() ?? 0;
    }
    case "close": await context?.close(); await browser?.close(); return null;
    default: throw new Error("Unknown browser operation: " + command.op);
  }
}

for await (const line of createInterface({ input: process.stdin, crlfDelay: Infinity })) {
  try {
    const value = await perform(JSON.parse(line));
    process.stdout.write(JSON.stringify({ ok: true, value }) + "\n");
  } catch (error) {
    process.stdout.write(JSON.stringify({ ok: false, error: String(error?.stack ?? error) }) + "\n");
  }
}
await browser?.close();
