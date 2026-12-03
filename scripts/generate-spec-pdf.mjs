// Builds build/spec/spec.pdf from the pages of the spec-pdf Jekyll build, with headless Chrome.
//
// Each page is loaded so that its scripts typeset the maths and highlight the code, and its
// rendered content is copied into one document: the title page, a table of contents, then the
// chapters. Chrome prints that document with page numbers in the footer and a PDF outline.
//
// Only Node's built-in modules are used. Chrome is driven over its DevTools protocol on a pipe.
//
// Usage: node scripts/generate-spec-pdf.mjs   (CHROME: the Chrome binary, default google-chrome)

import { spawn } from "node:child_process";
import { mkdtempSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";

const root = resolve(import.meta.dirname, "..");
const pdfBuildDir = join(root, "build/spec-pdf");
const pdfFile = join(root, "build/spec/spec.pdf");
const printFile = join(pdfBuildDir, "spec-print.html");
const chapterFiles = readdirSync(pdfBuildDir).filter(f => /^\d\d-.*\.html$/.test(f)).sort();

// --- a minimal DevTools protocol client over --remote-debugging-pipe

function launchChrome() {
  const profile = mkdtempSync(join(tmpdir(), "spec-pdf-chrome-"));
  const chrome = spawn(process.env.CHROME || "google-chrome", [
    "--headless", "--remote-debugging-pipe", `--user-data-dir=${profile}`,
    "--no-first-run", "--no-default-browser-check", "--disable-extensions", "--log-level=3",
    // the pages are local files that load stylesheets and scripts from CDNs
    "--allow-file-access-from-files",
  ], { stdio: ["ignore", "ignore", "inherit", "pipe", "pipe"] });
  let nextId = 1, buffered = "";
  const pending = new Map(), listeners = new Set();
  chrome.stdio[4].on("data", chunk => {
    const parts = (buffered + chunk.toString("utf8")).split("\0");
    buffered = parts.pop();
    for (const part of parts) {
      const msg = JSON.parse(part);
      const p = pending.get(msg.id);
      if (p) {
        pending.delete(msg.id);
        if (msg.error) p.reject(new Error(`${p.method}: ${msg.error.message}`)); else p.resolve(msg.result);
      } else for (const l of listeners) l(msg);
    }
  });
  chrome.on("exit", code => { for (const p of pending.values()) p.reject(new Error(`Chrome exited with ${code}`)); });
  const send = (method, params = {}, sessionId) => new Promise((resolve, reject) => {
    const id = nextId++;
    pending.set(id, { resolve, reject, method });
    chrome.stdio[3].write(JSON.stringify({ id, method, params, sessionId }) + "\0");
  });
  const exited = new Promise(resolve => chrome.once("exit", resolve));
  const close = async () => {
    send("Browser.close").catch(() => {});
    await exited;
    rmSync(profile, { recursive: true, force: true, maxRetries: 3 });
  };
  return { send, close, listeners };
}

async function openPage(cdp) {
  const { targetId } = await cdp.send("Target.createTarget", { url: "about:blank" });
  const { sessionId } = await cdp.send("Target.attachToTarget", { targetId, flatten: true });
  const send = (method, params) => cdp.send(method, params, sessionId);
  await send("Page.enable");
  await send("Emulation.setEmulatedMedia", { media: "print" });
  const evaluate = async (expression, arg) => {
    const fn = typeof expression === "function" ? `(${expression})(${JSON.stringify(arg)})` : expression;
    const { result, exceptionDetails } = await send("Runtime.evaluate", { expression: fn, awaitPromise: true, returnByValue: true });
    if (exceptionDetails) throw new Error(exceptionDetails.exception?.description ?? exceptionDetails.text);
    return result.value;
  };
  const load = async (file, readyExpression) => {
    const loaded = new Promise(resolve => {
      const l = msg => { if (msg.sessionId === sessionId && msg.method === "Page.loadEventFired") { cdp.listeners.delete(l); resolve(); } };
      cdp.listeners.add(l);
    });
    await send("Page.navigate", { url: pathToFileURL(file).href });
    await loaded;
    // main.js sets window.status once KaTeX and highlight.js are done
    const deadline = Date.now() + 60_000;
    while (!(await evaluate(readyExpression))) {
      if (Date.now() > deadline) throw new Error(`${file}: not ready after 60s`);
      await new Promise(r => setTimeout(r, 100));
    }
    await evaluate("document.fonts.ready.then(() => true)");
  };
  return { send, evaluate, load };
}

// --- runs in each page: make its ids unique across the spec, point links between chapters at
// the copies in the combined document, and return the rendered content

function extract(prefix) {
  const main = document.querySelector("main");
  const qualify = id => prefix + "-" + id;
  for (const el of main.querySelectorAll("[id]")) el.id = qualify(el.id);
  for (const el of main.querySelectorAll("a[name]")) el.name = qualify(el.name);
  for (const a of main.querySelectorAll("a[href]")) {
    const href = a.getAttribute("href");
    const m = href.match(/^(?:[^#]*\/)?(\d\d)-[^/#]*\.html(?:#(.*))?$/);
    if (href.startsWith("#")) a.setAttribute("href", "#" + qualify(href.slice(1)));
    else if (m) a.setAttribute("href", "#c" + m[1] + (m[2] ? "-" + m[2] : ""));
  }
  const headings = [...main.querySelectorAll("h1, h2")].map(h => ({ level: +h.tagName[1], id: h.id, text: h.textContent.trim() }));
  return {
    html: main.innerHTML,
    numberingCss: [...document.querySelectorAll("head style")].map(s => s.textContent).join("\n"),
    stylesheets: [...document.querySelectorAll("head link[rel=stylesheet]")].map(l => l.outerHTML),
    headings,
  };
}

// numbering.css counts headings from the chapter number of its page; keep each copy to its chapter
const scopeCss = (css, scope) => css.replace(/([^{}]+)\{/g, (_, selectors) =>
  selectors.split(",").map(s => `${scope} ${s.trim()}`).join(", ") + " {");

const escapeHtml = s => s.replace(/[&<>"]/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);

function tableOfContents(chapters) {
  const items = chapters.map(({ number, headings }) => {
    let section = 0;
    const entries = headings.map(h => h.level === 1
      ? `<li class="toc-1"><a href="#${h.id}">${number} ${escapeHtml(h.text)}</a></li>`
      : `<li class="toc-2"><a href="#${h.id}">${number}.${++section} ${escapeHtml(h.text)}</a></li>`);
    return entries.join("\n");
  });
  return `<section id="spec-toc"><h1 class="no-numbering">Table of Contents</h1><ol>\n${items.join("\n")}\n</ol></section>`;
}

const cdp = launchChrome();
try {
  const page = await openPage(cdp);

  await page.load(join(pdfBuildDir, "index.html"), "window.status === 'loaded'");
  const title = await page.evaluate(() => {
    for (const el of document.querySelectorAll(".hidden-print")) el.remove();
    return { header: document.querySelector("header").outerHTML, html: document.querySelector("main").innerHTML };
  });

  const chapters = [];
  for (const file of chapterFiles) {
    const number = parseInt(file, 10);
    await page.load(join(pdfBuildDir, file), "window.status === 'loaded'");
    chapters.push({ number, ...(await page.evaluate(extract, `c${file.slice(0, 2)}`)) });
  }

  const html = `<!DOCTYPE html>
<html>
<head>
<meta charset="utf-8">
<title>Scala Language Specification</title>
${chapters[0].stylesheets.join("\n")}
<link rel="stylesheet" type="text/css" href="public/stylesheets/screen-toc.css">
<style>
${chapters.map(c => scopeCss(c.numberingCss, `#c${String(c.number).padStart(2, "0")}`)).join("\n")}
.spec-chapter, #spec-toc { break-before: page; }
#spec-title header { background-color: #002835; }
#spec-toc ol { list-style: none; padding-left: 0; font-family: Heuristica, Georgia, serif; }
#spec-toc li { border-bottom: 1px dashed rgb(200, 200, 200); margin: 4px 0; }
#spec-toc .toc-1 { font-size: 18px; margin-top: 12px; }
#spec-toc .toc-2 { font-size: 14px; padding-left: 1.5em; }
#spec-toc a { text-decoration: none; color: black; }
</style>
</head>
<body>
<section id="spec-title">${title.header}<main>${title.html}</main></section>
${tableOfContents(chapters)}
<main id="content">
${chapters.map(c => `<section class="spec-chapter" id="c${String(c.number).padStart(2, "0")}">${c.html}</section>`).join("\n")}
</main>
</body>
</html>
`;
  writeFileSync(printFile, html);

  await page.load(printFile, "document.readyState === 'complete'");
  const footer = `<div style="width: 100%; text-align: center; font-size: 9px; font-family: 'Luxi Sans', sans-serif;"><span class="pageNumber"></span></div>`;
  const { data } = await page.send("Page.printToPDF", {
    paperWidth: 8.27, paperHeight: 11.69, // A4
    marginTop: 0.4, marginBottom: 0.6, marginLeft: 0.4, marginRight: 0.4,
    printBackground: true,
    displayHeaderFooter: true, headerTemplate: "<span></span>", footerTemplate: footer,
    generateDocumentOutline: true,
  });
  const pdf = Buffer.from(data, "base64");
  if (pdf.length === 0) throw new Error("Chrome produced an empty PDF");
  writeFileSync(pdfFile, pdf);
  console.log(`${pdfFile}: ${pdf.length} bytes from ${chapterFiles.length} chapters`);
} finally {
  await cdp.close();
}
