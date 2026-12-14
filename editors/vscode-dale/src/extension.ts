// The DaLe extension: syntax highlighting (the TextMate grammar in `syntaxes/`) and a client for
// the `dale-lsp` language server (diagnostics, go to definition, find references, hover, rename,
// document highlights, outline, workspace symbols, code lenses).

import * as fs from "fs";
import * as os from "os";
import * as path from "path";
import * as vscode from "vscode";
import * as lsp from "vscode-languageclient";
import {
  Executable,
  LanguageClient,
  LanguageClientOptions,
} from "vscode-languageclient/node";

let client: LanguageClient | undefined;
let output: vscode.LogOutputChannel | undefined;

export async function activate(context: vscode.ExtensionContext): Promise<void> {
  output = vscode.window.createOutputChannel("DaLe", { log: true });
  context.subscriptions.push(output);
  context.subscriptions.push(
    vscode.commands.registerCommand("dale.restartServer", restart),
    vscode.commands.registerCommand("dale.showReferences", showReferences),
    vscode.workspace.onDidChangeConfiguration((e) => {
      // Code lenses are asked for again by a new client.
      if (e.affectsConfiguration("dale.server.path") || e.affectsConfiguration("dale.codeLens.enabled")) {
        void restart();
      }
    }),
  );
  await start();
}

export async function deactivate(): Promise<void> {
  await stop();
}

async function start(): Promise<void> {
  const command = findServer();
  if (!command) {
    const build = "Build it with `cargo build -p dale-lsp --release` in the DaLe repository";
    void vscode.window.showWarningMessage(
      `DaLe: the language server \`dale-lsp\` was not found (setting \`dale.server.path\`, ` +
        `the PATH, target/release or target/debug of a workspace folder). ${build}, ` +
        `then run "DaLe: Restart Language Server". Syntax highlighting works without it.`,
    );
    return;
  }
  output?.info(`Starting ${command}`);
  const server: Executable = { command };
  const clientOptions: LanguageClientOptions = {
    documentSelector: [
      { scheme: "file", language: "dale" },
      { scheme: "untitled", language: "dale" },
    ],
    outputChannel: output,
    middleware: {
      provideCodeLenses: (document, token, next) =>
        codeLensEnabled() ? next(document, token) : [],
    },
  };
  client = new LanguageClient("dale", "DaLe", server, clientOptions);
  try {
    await client.start();
  } catch (e) {
    void vscode.window.showErrorMessage(`DaLe: cannot start ${command}: ${e}`);
    client = undefined;
  }
}

async function stop(): Promise<void> {
  const c = client;
  client = undefined;
  if (c) {
    await c.stop();
  }
}

async function restart(): Promise<void> {
  await stop();
  await start();
}

function codeLensEnabled(): boolean {
  return vscode.workspace.getConfiguration("dale").get<boolean>("codeLens.enabled", true);
}

/**
 * The command of the server's code lenses: shows locations in the peek view. The arguments come
 * in the types of the protocol (a URI string, a position, locations) and are converted to those
 * of the editor, which `editor.action.showReferences` takes.
 */
async function showReferences(uri: string, position: lsp.Position, locations: lsp.Location[]): Promise<void> {
  const conv = client?.protocol2CodeConverter;
  if (!conv) {
    return;
  }
  await vscode.commands.executeCommand(
    "editor.action.showReferences",
    conv.asUri(uri),
    conv.asPosition(position),
    locations.map((l) => conv.asLocation(l)),
  );
}

/** The server executable: the setting, else `dale-lsp` on the PATH, else a build in a workspace folder. */
function findServer(): string | undefined {
  const exe = process.platform === "win32" ? "dale-lsp.exe" : "dale-lsp";
  const configured = vscode.workspace.getConfiguration("dale").get<string>("server.path", "").trim();
  if (configured) {
    const folder = vscode.workspace.workspaceFolders?.[0]?.uri.fsPath ?? "";
    let p = configured.replace("${workspaceFolder}", folder);
    if (p === "~" || p.startsWith("~/")) {
      p = path.join(os.homedir(), p.slice(1));
    }
    if (!path.isAbsolute(p) && folder) {
      p = path.join(folder, p);
    }
    if (isExecutable(p)) {
      return p;
    }
    void vscode.window.showWarningMessage(`DaLe: dale.server.path \`${configured}\` is not an executable file.`);
  }
  for (const dir of (process.env.PATH ?? "").split(path.delimiter)) {
    if (dir && isExecutable(path.join(dir, exe))) {
      return path.join(dir, exe);
    }
  }
  for (const folder of vscode.workspace.workspaceFolders ?? []) {
    for (const profile of ["release", "debug"]) {
      const p = path.join(folder.uri.fsPath, "target", profile, exe);
      if (isExecutable(p)) {
        return p;
      }
    }
  }
  return undefined;
}

function isExecutable(p: string): boolean {
  try {
    if (!fs.statSync(p).isFile()) {
      return false;
    }
    fs.accessSync(p, fs.constants.X_OK);
    return true;
  } catch {
    return false;
  }
}
