const vscode = require('vscode');
const { spawn } = require('child_process');
const os = require('os');

const DEFAULT_EXECUTABLE = 'raskell';

let child = null;
let diagnostics = null;
let buffer = Buffer.alloc(0);
let nextId = 1;
const pending = new Map();
const openDocs = new Set();

function configuredExecutable() {
  const configured = vscode.workspace
    .getConfiguration('raskell')
    .get('executablePath', DEFAULT_EXECUTABLE);
  let executable = (configured || DEFAULT_EXECUTABLE).trim() || DEFAULT_EXECUTABLE;
  if (executable === '~') {
    executable = os.homedir();
  } else if (executable.startsWith('~/')) {
    executable = os.homedir() + executable.slice(1);
  }
  return executable;
}

function startServer() {
  if (child) return child;

  const executable = configuredExecutable();
  const proc = spawn(executable, ['lsp'], { stdio: ['pipe', 'pipe', 'pipe'] });
  child = proc;
  buffer = Buffer.alloc(0);

  proc.stdout.on('data', (chunk) => {
    if (child !== proc) return;
    buffer = Buffer.concat([buffer, chunk]);
    pumpMessages();
  });
  proc.stderr.on('data', () => {});
  proc.stdin?.on('error', () => {});
  proc.on('error', (err) => {
    if (child === proc) child = null;
    settlePending(null);
    vscode.window.showErrorMessage(
      `Raskell: could not start the language server (${executable}): ${err.message}`
    );
  });
  proc.on('exit', () => {
    if (child === proc) child = null;
    settlePending(null);
  });

  send({
    jsonrpc: '2.0',
    id: nextId++,
    method: 'initialize',
    params: {
      processId: process.pid,
      clientInfo: { name: 'vscode-raskell' },
      rootUri: vscode.workspace.workspaceFolders?.[0]?.uri.toString() ?? null,
      capabilities: {
        textDocument: {
          synchronization: { dynamicRegistration: false },
          completion: {
            contextSupport: false,
            completionItem: {
              snippetSupport: false,
              documentationFormat: ['markdown', 'plaintext'],
            },
          },
          hover: { contentFormat: ['markdown', 'plaintext'] },
          definition: {},
        },
      },
    },
  });
  return proc;
}

function stopServer() {
  const proc = child;
  if (!proc) return;
  child = null;
  buffer = Buffer.alloc(0);
  try {
    send({ jsonrpc: '2.0', id: nextId++, method: 'shutdown', params: null }, proc);
    send({ jsonrpc: '2.0', method: 'exit', params: null }, proc);
  } catch (_) {}
  proc.kill();
  settlePending(null);
}

function restartServer() {
  stopServer();
  diagnostics?.clear();
  openDocs.clear();
  startServer();
  for (const doc of vscode.workspace.textDocuments) {
    if (doc.languageId === 'raskell') didOpen(doc);
  }
}

function settlePending(value) {
  for (const { resolve } of pending.values()) resolve(value);
  pending.clear();
}

function pumpMessages() {
  for (;;) {
    const headerEnd = buffer.indexOf('\r\n\r\n');
    if (headerEnd < 0) return;
    const header = buffer.slice(0, headerEnd).toString();
    const match = /Content-Length: (\d+)/i.exec(header);
    if (!match) {
      buffer = buffer.slice(headerEnd + 4);
      continue;
    }
    const length = parseInt(match[1], 10);
    const bodyStart = headerEnd + 4;
    if (buffer.length < bodyStart + length) return;
    const body = buffer.slice(bodyStart, bodyStart + length).toString();
    buffer = buffer.slice(bodyStart + length);
    try {
      handleMessage(JSON.parse(body));
    } catch (_) {}
  }
}

function handleMessage(msg) {
  if (msg.id !== undefined && msg.method === undefined) {
    const entry = pending.get(msg.id);
    if (entry) {
      pending.delete(msg.id);
      entry.resolve(msg.error ? null : msg.result);
    }
    return;
  }
  if (msg.method === 'textDocument/publishDiagnostics' && msg.params) {
    const uri = vscode.Uri.parse(msg.params.uri);
    const diags = (msg.params.diagnostics || []).map((d) => {
      const range = toRange(d.range);
      const diag = new vscode.Diagnostic(range, d.message, severityOf(d.severity));
      diag.source = 'raskell';
      return diag;
    });
    diagnostics.set(uri, diags);
  }
}

function severityOf(s) {
  switch (s) {
    case 1: return vscode.DiagnosticSeverity.Error;
    case 2: return vscode.DiagnosticSeverity.Warning;
    case 3: return vscode.DiagnosticSeverity.Information;
    default: return vscode.DiagnosticSeverity.Hint;
  }
}

function send(payload, proc = child) {
  if (!proc || !proc.stdin || !proc.stdin.writable) return false;
  const body = JSON.stringify(payload);
  proc.stdin.write(`Content-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`);
  return true;
}

function notify(method, params) {
  send({ jsonrpc: '2.0', method, params });
}

function request(method, params) {
  if (!child) return Promise.resolve(null);
  const id = nextId++;
  return new Promise((resolve) => {
    pending.set(id, { resolve });
    if (!send({ jsonrpc: '2.0', id, method, params })) {
      pending.delete(id);
      resolve(null);
    }
  });
}

function toRange(range) {
  return new vscode.Range(
    range.start.line, range.start.character,
    range.end.line, range.end.character
  );
}

function toLspPosition(position) {
  return { line: position.line, character: position.character };
}

async function provideCompletionItems(document, position) {
  const result = await request('textDocument/completion', {
    textDocument: { uri: document.uri.toString() },
    position: toLspPosition(position),
  });
  if (!result || !Array.isArray(result.items)) return undefined;
  const items = result.items.map((item) => {
    const completion = new vscode.CompletionItem(
      item.label,
      completionKind(item.kind)
    );
    return completion;
  });
  return new vscode.CompletionList(items, !!result.isIncomplete);
}

function completionKind(kind) {
  switch (kind) {
    case 2: return vscode.CompletionItemKind.Method;
    case 3: return vscode.CompletionItemKind.Function;
    case 4: return vscode.CompletionItemKind.Constructor;
    case 5: return vscode.CompletionItemKind.Field;
    case 6: return vscode.CompletionItemKind.Variable;
    case 7: return vscode.CompletionItemKind.Class;
    case 8: return vscode.CompletionItemKind.Interface;
    case 9: return vscode.CompletionItemKind.Module;
    case 10: return vscode.CompletionItemKind.Property;
    case 13: return vscode.CompletionItemKind.Enum;
    case 14: return vscode.CompletionItemKind.Keyword;
    case 15: return vscode.CompletionItemKind.Snippet;
    case 21: return vscode.CompletionItemKind.Constant;
    case 24: return vscode.CompletionItemKind.Operator;
    case 25: return vscode.CompletionItemKind.TypeParameter;
    default: return vscode.CompletionItemKind.Text;
  }
}

async function provideHover(document, position) {
  const result = await request('textDocument/hover', {
    textDocument: { uri: document.uri.toString() },
    position: toLspPosition(position),
  });
  if (!result || !result.contents) return undefined;
  const contents = result.contents;
  let markdown = '';
  if (typeof contents === 'string') {
    markdown = contents;
  } else if (Array.isArray(contents)) {
    markdown = contents
      .map((part) => (typeof part === 'string' ? part : part.value || ''))
      .join('\n\n');
  } else {
    markdown = contents.value || '';
  }
  if (!markdown) return undefined;
  const range = result.range ? toRange(result.range) : undefined;
  return new vscode.Hover(new vscode.MarkdownString(markdown), range);
}

async function provideDefinition(document, position) {
  const result = await request('textDocument/definition', {
    textDocument: { uri: document.uri.toString() },
    position: toLspPosition(position),
  });
  if (!result) return undefined;
  const locations = Array.isArray(result) ? result : [result];
  return locations
    .filter((loc) => loc && loc.uri && loc.range)
    .map((loc) => new vscode.Location(vscode.Uri.parse(loc.uri), toRange(loc.range)));
}

function didOpen(doc) {
  if (doc.languageId !== 'raskell') return;
  startServer();
  openDocs.add(doc.uri.toString());
  notify('textDocument/didOpen', {
    textDocument: {
      uri: doc.uri.toString(),
      languageId: 'raskell',
      version: doc.version,
      text: doc.getText(),
    },
  });
}

function didChange(event) {
  const doc = event.document;
  if (doc.languageId !== 'raskell') return;
  if (!openDocs.has(doc.uri.toString())) return;
  notify('textDocument/didChange', {
    textDocument: { uri: doc.uri.toString(), version: doc.version },
    contentChanges: [{ text: doc.getText() }],
  });
}

function didClose(doc) {
  if (doc.languageId !== 'raskell') return;
  openDocs.delete(doc.uri.toString());
  notify('textDocument/didClose', { textDocument: { uri: doc.uri.toString() } });
  diagnostics?.delete(doc.uri);
}

function activate(context) {
  diagnostics = vscode.languages.createDiagnosticCollection('raskell');
  context.subscriptions.push(
    diagnostics,
    vscode.workspace.onDidOpenTextDocument(didOpen),
    vscode.workspace.onDidChangeTextDocument(didChange),
    vscode.workspace.onDidCloseTextDocument(didClose),
    vscode.workspace.onDidChangeConfiguration((event) => {
      if (event.affectsConfiguration('raskell.executablePath') && child) {
        restartServer();
      }
    }),
    vscode.commands.registerCommand('raskell.restartLanguageServer', () => {
      restartServer();
      vscode.window.showInformationMessage('Raskell language server restarted.');
    }),
    vscode.languages.registerCompletionItemProvider(
      'raskell',
      { provideCompletionItems },
      '.'
    ),
    vscode.languages.registerHoverProvider('raskell', { provideHover }),
    vscode.languages.registerDefinitionProvider('raskell', { provideDefinition })
  );
  vscode.workspace.textDocuments.forEach(didOpen);
}

function deactivate() {
  stopServer();
}

module.exports = { activate, deactivate };
