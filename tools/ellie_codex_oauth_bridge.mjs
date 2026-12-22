#!/usr/bin/env node

// Full Ellie's browser-authenticated completion bridge.
//
// One bounded JSON request arrives on stdin.  The bridge starts a private
// codex exec over stdio, asks for one ephemeral schema-constrained turn,
// rejects every tool-bearing event, and prints one small result JSON object.
// Prompts, replies, OAuth material, and Codex stderr are never logged.

import { spawn, spawnSync } from "node:child_process";
import {
  constants as fsConstants,
  accessSync,
  readFileSync,
  mkdirSync,
  mkdtempSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { delimiter, isAbsolute, join } from "node:path";

const INPUT_LIMIT = 2 * 1024 * 1024;
let input = Buffer.alloc(0);

process.stdin.on("data", (chunk) => {
  input = Buffer.concat([input, chunk]);
  if (input.length > INPUT_LIMIT) fail("limit", "bridge input exceeded its byte cap");
});
process.stdin.on("end", () => main(input));
process.stdin.resume();

let finished = false;
let child = null;
let watchdog = null;

function emit(value) {
  if (finished) return;
  finished = true;
  if (watchdog) clearTimeout(watchdog);
  stopTree(child);
  process.stdout.write(`${JSON.stringify(value)}\n`);
}

function fail(code, message) {
  emit({ ok: false, code, message });
}

function stopTree(proc) {
  if (!proc || proc.exitCode !== null || !proc.pid) return;
  try {
    if (process.platform === "win32") {
      spawnSync("taskkill.exe", ["/PID", String(proc.pid), "/T", "/F"], {
        windowsHide: true,
        stdio: "ignore",
      });
    } else {
      process.kill(-proc.pid, "SIGKILL");
    }
  } catch {
    try { proc.kill("SIGKILL"); } catch { /* already gone */ }
  }
}

function exactKeys(object, expected) {
  if (!object || typeof object !== "object" || Array.isArray(object)) return false;
  const actual = Object.keys(object).sort();
  return JSON.stringify(actual) === JSON.stringify([...expected].sort());
}

function parseRequest(bytes) {
  let value;
  try { value = JSON.parse(bytes.toString("utf8")); }
  catch { throw new Error("request is not JSON"); }
  const keys = [
    "cli_executable", "cli_arguments", "auth_home", "sandbox_root",
    "model", "response_timeout_ms", "max_response_bytes", "prompt",
    "output_schema",
  ];
  if (!exactKeys(value, keys)) throw new Error("request keys drifted");
  if (typeof value.cli_executable !== "string" || !value.cli_executable) throw new Error("cli executable missing");
  if (!Array.isArray(value.cli_arguments) || value.cli_arguments.some((x) => typeof x !== "string")) throw new Error("cli arguments invalid");
  if (typeof value.auth_home !== "string" || !isAbsolute(value.auth_home)) throw new Error("auth home must be absolute");
  if (typeof value.sandbox_root !== "string" || !isAbsolute(value.sandbox_root)) throw new Error("sandbox root must be absolute");
  if (typeof value.model !== "string" || !value.model) throw new Error("model missing");
  if (!Number.isInteger(value.response_timeout_ms) || value.response_timeout_ms < 1000 || value.response_timeout_ms > 120000) throw new Error("timeout invalid");
  if (!Number.isInteger(value.max_response_bytes) || value.max_response_bytes < 4096 || value.max_response_bytes > 1048576) throw new Error("response cap invalid");
  if (typeof value.prompt !== "string" || !value.prompt || Buffer.byteLength(value.prompt, "utf8") > INPUT_LIMIT) throw new Error("prompt invalid");
  if (!value.output_schema || typeof value.output_schema !== "object" || Array.isArray(value.output_schema)) throw new Error("output schema invalid");
  return value;
}

function executableOnPath(name) {
  if (isAbsolute(name) || name.includes("/") || name.includes("\\")) return name;
  // npm also installs an extensionless POSIX shell shim on Windows.  It can
  // pass accessSync but CreateProcess cannot execute it, so only accept a
  // native .exe here; the supported npm-native layout is resolved below.
  const extensions = process.platform === "win32" ? [".exe"] : [""];
  for (const directory of (process.env.PATH || "").split(delimiter)) {
    for (const extension of extensions) {
      const candidate = join(directory, `${name}${extension}`);
      try { accessSync(candidate, fsConstants.X_OK); return candidate; }
      catch { /* keep looking */ }
    }
  }
  return name;
}

function resolveCodexExecutable(requested) {
  const direct = executableOnPath(requested);
  try { accessSync(direct, fsConstants.X_OK); return direct; }
  catch { /* npm's native package is the next supported local layout */ }
  if (process.platform === "win32" && process.env.APPDATA) {
    const native = join(
      process.env.APPDATA, "npm", "node_modules", "@openai", "codex",
      "node_modules", "@openai", "codex-win32-x64", "vendor",
      "x86_64-pc-windows-msvc", "bin", "codex.exe",
    );
    try { accessSync(native, fsConstants.X_OK); return native; }
    catch { /* fail below without invoking a shell */ }
  }
  throw new Error("Codex CLI executable was not found");
}

function sanitizedEnvironment(codexHome) {
  const keep = [
    "SystemRoot", "WINDIR", "ComSpec", "PATH", "PATHEXT", "TEMP", "TMP",
    "USERPROFILE", "LOCALAPPDATA", "APPDATA", "ProgramFiles",
    "ProgramFiles(x86)", "PROCESSOR_ARCHITECTURE", "NUMBER_OF_PROCESSORS",
    "HTTP_PROXY", "HTTPS_PROXY", "NO_PROXY", "SSL_CERT_FILE", "SSL_CERT_DIR",
  ];
  const result = {};
  for (const key of keep) if (process.env[key] !== undefined) result[key] = process.env[key];
  result.CODEX_HOME = codexHome;
  return result;
}

function main(bytes) {
  let request;
  try { request = parseRequest(bytes); }
  catch { fail("malformed", "bridge request failed strict validation"); return; }

  try {
    mkdirSync(request.auth_home, { recursive: true });
    mkdirSync(request.sandbox_root, { recursive: true });
  } catch {
    fail("unavailable", "OAuth home or sandbox root is unavailable");
    return;
  }

  let codexExecutable;
  try { codexExecutable = resolveCodexExecutable(request.cli_executable); }
  catch { fail("unavailable", "Codex CLI is not installed"); return; }

  let bridgeScratch;
  try {
    bridgeScratch = mkdtempSync(join(request.sandbox_root, ".ellie-codex-"));
    writeFileSync(
      join(bridgeScratch, "reply.schema.json"),
      JSON.stringify(request.output_schema),
      { encoding: "utf8", flag: "wx" },
    );
  } catch {
    fail("unavailable", "Codex bridge scratch space is unavailable");
    return;
  }

  const schemaPath = join(bridgeScratch, "reply.schema.json");
  const answerPath = join(bridgeScratch, "last-message.json");
  const cleanup = () => {
    try { rmSync(bridgeScratch, { recursive: true, force: true }); }
    catch { /* best effort; never expose bridge artifacts */ }
  };

  child = spawn(
    codexExecutable,
    [
      ...request.cli_arguments,
      "exec",
      "--ignore-user-config",
      "--ignore-rules",
      "--skip-git-repo-check",
      "--ephemeral",
      "--model", request.model,
      "--sandbox", "read-only",
      "--cd", request.sandbox_root,
      "--output-schema", schemaPath,
      "--output-last-message", answerPath,
      "--json",
      "-",
    ],
    {
      cwd: request.sandbox_root,
      detached: process.platform !== "win32",
      env: sanitizedEnvironment(request.auth_home),
      stdio: ["pipe", "pipe", "pipe"],
      windowsHide: true,
    },
  );

  watchdog = setTimeout(
    () => fail("timeout", "Codex OAuth completion timed out"),
    request.response_timeout_ms,
  );

  let stdoutBytes = 0;
  let stderrBytes = 0;
  let stdoutBuffer = "";
  let sawTurnCompleted = false;

  child.on("error", () => {
    cleanup();
    fail("unavailable", "Codex completion process could not start");
  });
  child.on("close", (code) => {
    if (finished) { cleanup(); return; }
    if (code !== 0 || !sawTurnCompleted) {
      cleanup();
      fail("transport", code === 0
        ? "Codex completion exited before completing a turn"
        : "Codex completion failed");
      return;
    }
    let envelope;
    try {
      const answer = readFileSync(answerPath, "utf8");
      if (Buffer.byteLength(answer, "utf8") > request.max_response_bytes) {
        cleanup();
        fail("limit", "Codex final answer exceeded the byte cap");
        return;
      }
      envelope = JSON.parse(answer);
    } catch {
      cleanup();
      fail("malformed", "Codex final answer was not JSON");
      return;
    }
    cleanup();
    emit({ ok: true, envelope });
  });
  child.stderr.on("data", (chunk) => {
    stderrBytes += chunk.length;
    if (stderrBytes > request.max_response_bytes) fail("limit", "Codex diagnostics exceeded the byte cap");
  });

  const handleLine = (line) => {
    if (!line) return;
    if (stdoutBytes > request.max_response_bytes) {
      cleanup();
      fail("limit", "Codex protocol output exceeded the byte cap");
      return;
    }
    let message;
    try { message = JSON.parse(line); }
    catch { cleanup(); fail("malformed", "Codex emitted malformed protocol data"); return; }

    if (message.type === "error" || message.type === "turn.failed") {
      cleanup();
      fail("transport", "Codex completion reported an error");
      return;
    }
    if (typeof message.type === "string"
        && (message.type.includes("request_approval") || message.type.endsWith(".request"))) {
      cleanup();
      fail("policy", "Codex attempted an interactive or approval request");
      return;
    }
    if (message.type === "item.started" || message.type === "item.completed") {
      const item = message.item;
      const allowed = new Set(["user_message", "agent_message", "reasoning"]);
      if (!item || !allowed.has(item.type)) {
        cleanup();
        fail("policy", "Codex attempted a tool or non-completion action");
        return;
      }
      return;
    }
    if (message.type === "turn.completed") {
      sawTurnCompleted = true;
    }
  };

  child.stdout.on("data", (chunk) => {
    stdoutBytes += chunk.length;
    stdoutBuffer += chunk.toString("utf8");
    let newline;
    while ((newline = stdoutBuffer.indexOf("\n")) !== -1) {
      const line = stdoutBuffer.slice(0, newline).replace(/\r$/, "");
      stdoutBuffer = stdoutBuffer.slice(newline + 1);
      handleLine(line);
      if (finished) return;
    }
  });
  child.stdout.on("end", () => {
    if (!finished && stdoutBuffer.trim()) handleLine(stdoutBuffer.trim());
  });

  child.stdin.end(request.prompt, "utf8");
}
