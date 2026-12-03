// Builds build/spec/spec.pdf from the pages of the spec-pdf Jekyll build, with headless Chrome.
//
// Each page is loaded so that its scripts typeset the maths and highlight the code, and its
// rendered content is copied into one document: the title page, a table of contents, then the
// chapters. Chrome prints that document with page numbers in the footer and a PDF outline.
// The page numbers in the table of contents are read from the outline of a first print.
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
  // numbering.css numbers examples separately from subsections
  const headings = [...main.querySelectorAll("h1, h2, h3")].filter(h => !(h.tagName === "H3" && h.id.includes("example")))
    .map(h => ({ level: +h.tagName[1], id: h.id, text: h.textContent.trim() }));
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
    let section = 0, subsection = 0;
    const entries = headings.map(h => {
      const n = h.level === 1 ? `${number}`
        : h.level === 2 ? (subsection = 0, `${number}.${++section}`)
        : `${number}.${section}.${++subsection}`;
      // the page number is filled in after a first print; the placeholder keeps the layout
      return `<li class="toc-${h.level}"><a href="#${h.id}"><span>${n} ${escapeHtml(h.text)}</span><span class="toc-page" data-id="${h.id}">000</span></a></li>`;
    });
    return entries.join("\n");
  });
  return `<section id="spec-toc"><h1 class="no-numbering">Table of Contents</h1><ol>\n${items.join("\n")}\n</ol></section>`;
}

// --- the page of each entry of the outline of a PDF that Chrome printed, in document order.
// Chrome writes the outline and page tree as plain objects, without object streams.

function decodePdfString(s) {
  let bytes;
  if (s.startsWith("<")) bytes = Buffer.from(s.slice(1, -1).replace(/\s/g, ""), "hex");
  else bytes = Buffer.from(s.slice(1, -1).replace(/\\([0-7]{1,3}|.)/gs, (_, e) =>
    /^[0-7]/.test(e) ? String.fromCharCode(parseInt(e, 8)) : ({ n: "\n", r: "\r", t: "\t", b: "\b", f: "\f" })[e] ?? e), "latin1");
  if (bytes[0] === 0xfe && bytes[1] === 0xff) return Buffer.from(bytes.subarray(2)).swap16().toString("utf16le");
  return bytes.toString("latin1");
}

function outlinePages(pdf) {
  const objects = new Map();
  for (const m of pdf.toString("latin1").matchAll(/(\d+) 0 obj\b([\s\S]*?)\bendobj/g)) objects.set(+m[1], m[2]);
  const ref = (body, key) => { const m = body?.match(new RegExp(`/${key}\\s*(\\d+) 0 R`)); return m ? +m[1] : undefined; };
  const catalog = [...objects.values()].find(b => /\/Type\s*\/Catalog\b/.test(b));
  const pageNumbers = new Map();
  const walkPages = n => {
    const body = objects.get(n);
    if (/\/Type\s*\/Pages\b/.test(body)) for (const k of body.match(/\/Kids\s*\[([^\]]*)\]/)[1].matchAll(/(\d+) 0 R/g)) walkPages(+k[1]);
    else pageNumbers.set(n, pageNumbers.size + 1);
  };
  walkPages(ref(catalog, "Pages"));
  const entries = [];
  const walkOutline = n => {
    for (; n !== undefined; n = ref(objects.get(n), "Next")) {
      const body = objects.get(n);
      const title = body.match(/\/Title\s*(\((?:\\[\s\S]|[^\\)])*\)|<[0-9A-Fa-f\s]*>)/);
      const dest = body.match(/\/Dest\s*\[\s*(\d+) 0 R/);
      entries.push({ title: title ? decodePdfString(title[1]) : "", page: dest && pageNumbers.get(+dest[1]) });
      walkOutline(ref(body, "First"));
    }
  };
  walkOutline(ref(objects.get(ref(catalog, "Outlines")), "First"));
  return entries;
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
#spec-toc .toc-3 { font-size: 12px; padding-left: 3em; margin: 2px 0; }
#spec-toc a { text-decoration: none; color: black; display: flex; justify-content: space-between; gap: 1em; }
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
  const print = async () => Buffer.from((await page.send("Page.printToPDF", {
    paperWidth: 8.27, paperHeight: 11.69, // A4
    marginTop: 0.4, marginBottom: 0.6, marginLeft: 0.4, marginRight: 0.4,
    printBackground: true,
    displayHeaderFooter: true, headerTemplate: "<span></span>", footerTemplate: footer,
    generateDocumentOutline: true,
  })).data, "base64");

  // Chrome's outline has one entry per rendered heading, in document order
  const headings = await page.evaluate(() => [...document.querySelectorAll("h1, h2, h3, h4, h5, h6")]
    .filter(h => h.getClientRects().length > 0 && h.textContent.trim() !== "")
    .map(h => ({ id: h.id, text: h.textContent.replace(/\s+/g, " ").trim() })));
  const pagesOf = pdf => {
    const outline = outlinePages(pdf);
    // a heading with maths can appear twice over in its outline title
    const mismatch = headings.findIndex((h, i) => !outline[i]?.title.replace(/\s+/g, " ").includes(h.text));
    if (outline.length !== headings.length || mismatch >= 0)
      throw new Error(`the PDF outline does not match the headings: ${outline.length} entries for ${headings.length} headings, ` +
        `first difference at ${mismatch}: ${JSON.stringify(outline[mismatch]?.title)} for ${JSON.stringify(headings[mismatch]?.text)}`);
    return Object.fromEntries(headings.map((h, i) => [h.id, outline[i].page]));
  };

  const first = await print();
  const pages = pagesOf(first);
  await page.evaluate(pages => {
    for (const span of document.querySelectorAll(".toc-page")) span.textContent = pages[span.dataset.id];
  }, pages);
  const pdf = await print();
  // the numbers replace placeholders of the same width, so no heading should have moved
  const moved = Object.entries(pagesOf(pdf)).filter(([id, p]) => pages[id] !== p);
  if (moved.length > 0) throw new Error(`headings moved between the two prints: ${moved.map(([id]) => id).join(", ")}`);
  writeFileSync(pdfFile, pdf);
  console.log(`${pdfFile}: ${pdf.length} bytes from ${chapterFiles.length} chapters`);
} finally {
  await cdp.close();
}
