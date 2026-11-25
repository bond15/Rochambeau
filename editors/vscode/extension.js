const vscode = require('vscode');
const { execFile } = require('node:child_process');
const fs = require('node:fs');
const path = require('node:path');
const unicode = require('./unicode.json');

function checkerFor(uri) {
  const root = vscode.workspace.getWorkspaceFolder(uri)?.uri.fsPath;
  const configured = vscode.workspace.getConfiguration('rochambeau', uri).get('executablePath');
  if (configured) return path.resolve(root || path.dirname(uri.fsPath), configured);
  const built = root && path.join(root, '_build', 'default', 'bin', 'rochambeau.exe');
  return built && fs.existsSync(built) ? built : 'rochambeau';
}

function checkFile(uri, signal) {
  return new Promise(resolve => {
    execFile(checkerFor(uri), ['check', uri.fsPath], { signal }, (error, stdout, stderr) => {
      if (error?.code === 'ENOENT') {
        resolve({ status: 'error', output: 'Checker not found. Build Rochambeau or set rochambeau.executablePath.' });
      } else {
        resolve(error
          ? { status: 'error', output: stderr.trim() || error.message }
          : { status: 'success', output: stdout.trim() });
      }
    });
  });
}

function escapeHtml(text) {
  return text.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
}

const unicodeProvider = {
  provideCompletionItems(document, position) {
    const beforeCursor = document.lineAt(position.line).text.slice(0, position.character);
    const match = beforeCursor.match(/\\[A-Za-z]*$/);
    if (!match) return [];

    const start = position.translate(0, -match[0].length);
    const range = new vscode.Range(start, position);
    return Object.entries(unicode).map(([name, symbol]) => {
      const item = new vscode.CompletionItem('\\' + name, vscode.CompletionItemKind.Text);
      item.detail = symbol;
      item.insertText = symbol;
      item.range = range;
      return item;
    });
  }
};

function activate(context) {
  let panel;
  let run;
  let result;

  function render() {
    if (!panel || !result) return;
    const { filename, output, edited, status } = result;
    panel.webview.html = `<!doctype html>
      <meta http-equiv="Content-Security-Policy" content="default-src 'none'; style-src 'unsafe-inline'">
      <style>
        .success { color: var(--vscode-terminal-ansiBlue); }
        .error { color: var(--vscode-terminal-ansiRed); }
      </style>
      <strong>${escapeHtml(filename)}</strong>
      ${edited ? '<p>Edited since last check.</p>' : ''}
      <pre class="${status}">${escapeHtml(output)}</pre>`;
  }

  context.subscriptions.push(
    vscode.languages.registerCompletionItemProvider('rochambeau', unicodeProvider, '\\'),
    vscode.workspace.onDidChangeTextDocument(({ document }) => {
      if (result && !result.edited && result.uri === document.uri.toString() &&
          result.version !== document.version) {
        result.edited = true;
        render();
      }
    }),
    vscode.commands.registerCommand('rochambeau.checkCurrentFile', async () => {
      const doc = vscode.window.activeTextEditor?.document;
      if (!doc || doc.languageId !== 'rochambeau') return;
      if (!vscode.workspace.isTrusted) {
        vscode.window.showWarningMessage('Rochambeau requires a trusted workspace to run the checker.');
        return;
      }
      if (doc.uri.scheme !== 'file') {
        vscode.window.showWarningMessage('Save the Rochambeau source as a local .ro file first.');
        return;
      }

      run?.abort();
      const current = new AbortController();
      run = current;
      if (doc.isDirty && !(await doc.save())) {
        if (run === current) vscode.window.showWarningMessage('Save the file to check it.');
        return;
      }
      if (current.signal.aborted) return;

      result = { uri: doc.uri.toString(), filename: path.basename(doc.uri.fsPath),
                 version: doc.version, status: 'pending', output: 'Checking…', edited: false };
      if (!panel) {
        panel = vscode.window.createWebviewPanel(
          'rochambeau.result', 'Rochambeau: Results',
          { viewColumn: vscode.ViewColumn.Beside, preserveFocus: true },
          { enableScripts: false, localResourceRoots: [] }
        );
        panel.onDidDispose(() => { panel = undefined; });
      } else {
        panel.reveal(vscode.ViewColumn.Beside, true);
      }
      render();
      const { status, output } = await checkFile(doc.uri, current.signal);
      if (!current.signal.aborted) {
        result.status = status;
        result.output = output;
        render();
        return output;
      }
    }),
    { dispose() { run?.abort(); panel?.dispose(); } }
  );
}

module.exports = { activate };
