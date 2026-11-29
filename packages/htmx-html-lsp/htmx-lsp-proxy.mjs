#!/usr/bin/env node
// Transparent LSP proxy for vscode-html-language-server that adds HTML custom data
// (e.g. htmx 4 attributes). The server fetches custom data through a client request
// (`html/customDataContent`) that only VS Code implements; this proxy answers it.
//
// Usage: htmx-lsp-proxy.mjs [--data file.json]... -- <real-server> [args...]
// Default data: htmx4.html-data.json next to this script.
import { spawn } from "node:child_process";
import { readFile } from "node:fs/promises";
import { fileURLToPath, pathToFileURL } from "node:url";
import path from "node:path";

const argv = process.argv.slice(2);
const sep = argv.indexOf("--");
if (sep === -1 || sep === argv.length - 1) {
  console.error("usage: htmx-lsp-proxy.mjs [--data file.json]... -- <server> [args...]");
  process.exit(2);
}
const ours = argv.slice(0, sep);
const [cmd, ...cmdArgs] = argv.slice(sep + 1);

const dataFiles = [];
for (let i = 0; i < ours.length; i++) if (ours[i] === "--data") dataFiles.push(ours[++i]);
if (!dataFiles.length) dataFiles.push(path.join(path.dirname(fileURLToPath(import.meta.url)), "htmx4.html-data.json"));
const dataUris = dataFiles.map((f) => pathToFileURL(path.resolve(f)).href);

const server = spawn(cmd, cmdArgs, { stdio: ["pipe", "pipe", "inherit"] });
server.on("exit", (code, signal) => process.exit(code ?? (signal ? 1 : 0)));
server.on("error", (err) => { console.error(`htmx-lsp-proxy: failed to start ${cmd}: ${err.message}`); process.exit(1); });

const send = (stream, msg) => {
  const body = Buffer.from(JSON.stringify(msg), "utf8");
  stream.write(`Content-Length: ${body.length}\r\n\r\n`);
  stream.write(body);
};

// Minimal LSP framing reader. Calls onMessage(parsedJson, rawFrame).
function reader(onMessage) {
  let buf = Buffer.alloc(0);
  return (chunk) => {
    buf = Buffer.concat([buf, chunk]);
    for (;;) {
      const headerEnd = buf.indexOf("\r\n\r\n");
      if (headerEnd === -1) return;
      const m = /content-length:\s*(\d+)/i.exec(buf.subarray(0, headerEnd).toString("ascii"));
      if (!m) { buf = buf.subarray(headerEnd + 4); continue; } // malformed header: drop it
      const start = headerEnd + 4, end = start + Number(m[1]);
      if (buf.length < end) return;
      const frame = buf.subarray(0, end);
      const body = buf.subarray(start, end).toString("utf8");
      buf = buf.subarray(end);
      let msg;
      try { msg = JSON.parse(body); } catch { msg = null; }
      onMessage(msg, frame);
    }
  };
}

// Editor -> server: inject dataPaths into `initialize`, pass everything else through untouched.
process.stdin.on("data", reader((msg, frame) => {
  if (msg?.method === "initialize") {
    msg.params ??= {};
    const opts = (msg.params.initializationOptions ??= {});
    opts.dataPaths = [...(opts.dataPaths ?? []), ...dataUris];
    send(server.stdin, msg);
  } else {
    server.stdin.write(frame);
  }
}));
process.stdin.on("end", () => server.stdin.end());

// Server -> editor: answer html/customDataContent ourselves, pass everything else through.
server.stdout.on("data", reader(async (msg, frame) => {
  if (msg?.method !== "html/customDataContent") return process.stdout.write(frame);
  const uri = Array.isArray(msg.params) ? msg.params[0] : msg.params;
  try {
    send(server.stdin, { jsonrpc: "2.0", id: msg.id, result: await readFile(fileURLToPath(uri), "utf8") });
  } catch (err) {
    send(server.stdin, { jsonrpc: "2.0", id: msg.id, error: { code: -32603, message: String(err) } });
  }
}));
