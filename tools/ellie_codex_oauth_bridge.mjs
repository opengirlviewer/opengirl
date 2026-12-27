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

// Why a turn failed, from Codex's own sentences (github.com/openai/codex: codex-rs
// protocol/src/error.rs and login/src/auth/manager.rs, read 2026-12-21). Only the class
// leaves this process, never the text.
const AUTH_TEXT = /access token could not be refreshed|sign in again|not logged in|\b401\b|unauthorized/i;
const QUOTA_TEXT = /hit your usage limit|quota exceeded|upgrade to plus|out of credits|spend (limit|cap)|rate limit exceeded|\b429\b/i;
const MODEL_TEXT = /\bmodel\b.*(not supported|does not exist|not found|not available|requires a newer version|has been deprecated)|not have access to (the )?model\b|\bunknown model\b|\bmodel_not_found\b/i;
// The second half: a Codex from before April 2026 stops at our own options, before it asks anything.
const CODEX_TOO_OLD = /requires a newer version of codex|unexpected argument '--(ignore-user-config|ignore-rules|ephemeral|output-schema|output-last-message)'/i;
const PLAN_WITHOUT_CODEX = /to use codex with your chatgpt plan, upgrade/i;   // before QUOTA_TEXT, which knows "upgrade to plus"
const BUSY_TEXT = /at capacity|high demand|capacity (is )?unavailable|status:? 5\d\d/i;
const NETWORK_TEXT = /connection failed|stream disconnected|request timed out|error sending request|error while reading the server response|reconnecting/i;
const ANSWER_CUT = /incomplete response returned/i;   // before NETWORK_TEXT, which knows "stream disconnected": the server ended the answer

function classifyFailure(text, model) {
  if (CODEX_TOO_OLD.test(text)) return ["codex_update", "Codex is too old for the model"];
  if (PLAN_WITHOUT_CODEX.test(text)) return ["codex_plan", "the account's plan has no Codex"];
  if (AUTH_TEXT.test(text)) return ["auth", "Codex sign-in has expired or is missing"];
  if (QUOTA_TEXT.test(text)) return ["quota", "Codex usage limit reached"];
  if (MODEL_TEXT.test(text)) {
    return modelArguments(model).length > 0
      ? ["codex_model", "the named model was refused"]
      : ["codex_plan", "the account's default model was refused"];
  }
  if (BUSY_TEXT.test(text)) return ["busy", "Codex service is busy or failing"];
  if (ANSWER_CUT.test(text)) return ["transport", "the server ended the answer early"];
  if (NETWORK_TEXT.test(text)) return ["network", "Codex could not be reached"];
  return ["transport", "Codex completion failed"];
}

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

// [ELLIE-MODEL-AUTO] 2026-12-23: Ellie names no Codex model. Codex then takes the
// default of the user's own account, so a model OpenAI retires no longer stops her.
// "auto" is what the shipped ellie-providers.json says. The other name is the one WE
// shipped before (OpenAI retired it on 2026-12-23): an update never replaces that file,
// so the old name is read as "auto" here. A name the user wrote by hand is passed on.
const NO_MODEL_NAMED = new Set(["auto", "gpt-5.6-sol"]);

function modelArguments(model) {
  return NO_MODEL_NAMED.has(model.trim()) ? [] : ["--model", model];
}

// [ELLIE-CODEX-FEWER] 2026-12-23: Ellie wants one answer in words, nothing else. These switch
// off what Codex brings along for programmers: every request gets shorter, and fewer turns end
// in "policy" because the model reached for one of them. Tried with the real 0.122.0 and 0.180.0.
// Before a name is added: every version since 0.122 must know it, 0.180 stops at an unknown one.
const NOT_NEEDED = [
  'approval_policy="never"',
  'web_search="disabled"',
  "features.shell_tool=false",
  "features.unified_exec=false",
  "features.multi_agent=false",
  "features.apps=false",
  "features.plugins=false",
  "features.image_generation=false",
  "skills.include_instructions=false",   // a list of skill files with their full paths
  // Usage statistics for OpenAI: on by default, and --ignore-user-config below also ignores the
  // user's own "off" in Codex's settings file.
  "analytics.enabled=false",
].flatMap((setting) => ["-c", setting]);

// Codex can start helpers of its own, unseen: each one asks further questions on the user's plan
// (measured with 0.154.0: one helper = 3 requests instead of 1). Which setting stops that depends on
// the version, and a Codex that doesn't know a setting ends before its first line. So 'main' tries
// these from the top; a Codex that ends that way is started again with the next one.
const NO_HELPERS = [
  "agents.enabled=false",   // since 0.145: no such tool at all, and a shorter request
  "features.multi_agent_v2.max_concurrent_threads_per_session=1",   // since 0.126: 1 = Ellie's own turn
  null,   // before that features.multi_agent=false above is enough
];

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
  result.CODEX_EXEC_SERVER_URL = "none";   // Codex's own word for "no folder and no shell in this session"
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

  const startCodex = (round) => {
    const noHelpers = NO_HELPERS[round] ? ["-c", NO_HELPERS[round]] : [];
    child = spawn(
      codexExecutable,
      [
        ...request.cli_arguments,
        ...NOT_NEEDED, ...noHelpers,   // before "exec": 0.122 forgets the user's own -c when there is one after it
        "exec",
        "--ignore-user-config",
        "--ignore-rules",
        "--skip-git-repo-check",
        "--ephemeral",
        ...modelArguments(request.model),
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

    let stdoutBytes = 0;
    let stderrBytes = 0;
    let stdoutBuffer = "";
    let sawTurnCompleted = false;
    let lastError = "";
    let stderrHead = "";

    child.on("error", () => {
      cleanup();
      fail("unavailable", "Codex completion process could not start");
    });
    child.on("close", (code) => {
      if (finished) { cleanup(); return; }
      // Not one line came, so nothing was asked yet.
      if (code !== 0 && stdoutBytes === 0 && round + 1 < NO_HELPERS.length) {
        startCodex(round + 1);
        return;
      }
      if (code !== 0 || !sawTurnCompleted) {
        cleanup();
        fail(...classifyFailure(lastError || stderrHead, request.model));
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
      if (stderrHead.length < 4096) stderrHead += chunk.toString("utf8").slice(0, 4096);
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

      // "error" is not the end: Codex reports a lost connection this way and tries again
      // by itself. "turn.failed", or an exit without a completed turn, is.
      if (message.type === "error") {
        lastError = String(message.message ?? "");
        return;
      }
      if (message.type === "turn.failed") {
        cleanup();
        fail(...classifyFailure(String(message.error?.message ?? lastError), request.model));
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
        // "error" is how codex exec prints a WARNING (text only, no tool): the turn goes on after it,
        // so it must neither lose a good answer nor hide the refusal that follows.
        const allowed = new Set(["user_message", "agent_message", "reasoning", "error"]);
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

    // A Codex that ends at once leaves the rest of a long prompt unread. 'close' tells what happened.
    child.stdin.on("error", () => {});
    child.stdin.end(request.prompt, "utf8");
  };

  watchdog = setTimeout(
    () => fail("timeout", "Codex OAuth completion timed out"),
    request.response_timeout_ms,
  );
  startCodex(0);
}
