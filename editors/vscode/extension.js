const vscode = require('vscode');
const { spawn } = require('child_process');

let child = null;
let diagnostics = null;
let buffer = Buffer.alloc(0);
let nextId = 1;
const openDocs = new Set();

function startServer(context) {
  if (child) return child;
  child = spawn('raskell', ['lsp'], { stdio: ['pipe', 'pipe', 'pipe'] });
  diagnostics = vscode.languages.createDiagnosticCollection('raskell');
  context.subscriptions.push(diagnostics);

  child.stdout.on('data', (chunk) => {
    buffer = Buffer.concat([buffer, chunk]);
    pumpMessages();
  });
  child.stderr.on('data', () => {});
  child.on('exit', () => { child = null; });

  send({
    jsonrpc: '2.0',
    id: nextId++,
    method: 'initialize',
    params: {
      processId: process.pid,
      rootUri: vscode.workspace.workspaceFolders?.[0]?.uri.toString() ?? null,
      capabilities: { textDocument: { synchronization: { dynamicRegistration: false } } },
    },
  });
  return child;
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
  if (msg.method === 'textDocument/publishDiagnostics' && msg.params) {
    const uri = vscode.Uri.parse(msg.params.uri);
    const diags = (msg.params.diagnostics || []).map((d) => {
      const range = new vscode.Range(
        d.range.start.line, d.range.start.character,
        d.range.end.line, d.range.end.character
      );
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

function send(payload) {
  if (!child) return;
  const body = JSON.stringify(payload);
  child.stdin.write(`Content-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`);
}

function notify(method, params) {
  send({ jsonrpc: '2.0', method, params });
}

function didOpen(doc) {
  if (doc.languageId !== 'raskell') return;
  startServer(extensionContext);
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

let extensionContext = null;

function activate(context) {
  extensionContext = context;
  context.subscriptions.push(
    vscode.workspace.onDidOpenTextDocument(didOpen),
    vscode.workspace.onDidChangeTextDocument(didChange),
    vscode.workspace.onDidCloseTextDocument(didClose)
  );
  vscode.workspace.textDocuments.forEach(didOpen);
}

function deactivate() {
  if (child) {
    send({ jsonrpc: '2.0', id: nextId++, method: 'shutdown', params: null });
    notify('exit', null);
    child.kill();
    child = null;
  }
}

module.exports = { activate, deactivate };
