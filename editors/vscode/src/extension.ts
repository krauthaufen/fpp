import * as cp from 'child_process';
import * as fs from 'fs';
import * as os from 'os';
import * as path from 'path';
import * as vscode from 'vscode';
import {
    LanguageClient,
    LanguageClientOptions,
    ServerOptions,
    TransportKind,
} from 'vscode-languageclient/node';

let client: LanguageClient | undefined;
let extensionRoot = '';

// ---- finding the tools ------------------------------------------------------
//
// Three ways to get the compiler and the language server, in order:
//   1. explicit settings (`fpp.server.path`, `fpp.cli.path`);
//   2. the binaries BUNDLED in a platform-specific .vsix (bin/<platform>/),
//      self-contained, so nothing else needs to be installed;
//   3. a checkout of the compiler as the workspace: `dotnet run` against the
//      projects, so an edit to the compiler is one rebuild from being live.
// Finally `fpp` on PATH for the CLI.

function exe(name: string): string {
    return process.platform === 'win32' ? name + '.exe' : name;
}

/// The bundled tool directory, or undefined when this .vsix carries none.
function bundledDir(): string | undefined {
    const dir = path.join(extensionRoot, 'bin', `${process.platform}-${process.arch}`);
    return fs.existsSync(dir) ? dir : undefined;
}

/// A .vsix does not reliably keep the executable bit, and a binary published
/// on another machine carries no code signature, which arm64 macOS refuses to
/// run. Both are fixed once, on first use.
function prepareBundled(dir: string): void {
    const marker = path.join(dir, '.prepared');
    if (fs.existsSync(marker)) { return; }
    for (const name of ['fpp', 'Fpp.Lsp', 'tools/wasm-merge', 'tools/wasm-tools', 'tools/wasmtime', 'tools/esbuild', 'lib/libbinaryen.dylib']) {
        const p = path.join(dir, name.endsWith('.dylib') ? name : exe(name));
        if (!fs.existsSync(p)) { continue; }
        if (process.platform !== 'win32') {
            try { fs.chmodSync(p, 0o755); } catch { /* read-only install: leave it */ }
        }
        if (process.platform === 'darwin') {
            try { cp.execFileSync('codesign', ['--force', '-s', '-', p], { stdio: 'ignore' }); } catch { /* best effort */ }
        }
    }
    try { fs.writeFileSync(marker, ''); } catch { /* best effort */ }
}

function checkoutRoot(): string | undefined {
    const folder = vscode.workspace.workspaceFolders?.[0];
    if (!folder) { return undefined; }
    const root = folder.uri.fsPath;
    return fs.existsSync(path.join(root, 'src', 'Fpp.Lsp', 'Fpp.Lsp.fsproj')) ? root : undefined;
}

function serverOptions(): ServerOptions {
    const config = vscode.workspace.getConfiguration('fpp');
    const explicit = (config.get<string>('server.path') ?? '').trim();
    if (explicit.length > 0) {
        return { command: explicit, transport: TransportKind.stdio };
    }
    const dir = bundledDir();
    if (dir) {
        prepareBundled(dir);
        return { command: path.join(dir, exe('Fpp.Lsp')), transport: TransportKind.stdio };
    }
    const root = checkoutRoot() ?? process.cwd();
    const rel = config.get<string>('server.project') ?? 'src/Fpp.Lsp/Fpp.Lsp.fsproj';
    const project = path.isAbsolute(rel) ? rel : path.join(root, rel);
    return {
        command: 'dotnet',
        // --no-build would be faster but silently serves a stale server after
        // a compiler change, which is exactly the confusing case to avoid
        args: ['run', '--project', project, '-c', 'Release', '--'],
        transport: TransportKind.stdio,
        options: { cwd: root },
    };
}

/// How to run the CLI, as a shell command prefix.
function cliCommand(): string {
    const config = vscode.workspace.getConfiguration('fpp');
    const explicit = (config.get<string>('cli.path') ?? '').trim();
    if (explicit.length > 0) { return quote(explicit); }
    const dir = bundledDir();
    if (dir) {
        prepareBundled(dir);
        return quote(path.join(dir, exe('fpp')));
    }
    const root = checkoutRoot();
    if (root) {
        return `dotnet run --project ${quote(path.join(root, 'src', 'Fpp.Cli', 'Fpp.Cli.fsproj'))} -c Release --`;
    }
    return 'fpp';
}

/// wasmtime runs what `fpp build` produces: bundled in a platform .vsix
/// (tools/), else a user install.
function findWasmtime(): string | undefined {
    const config = vscode.workspace.getConfiguration('fpp');
    const explicit = (config.get<string>('wasmtime.path') ?? '').trim();
    if (explicit.length > 0) { return explicit; }
    const dir = bundledDir();
    if (dir) {
        prepareBundled(dir);
        const bundled = path.join(dir, 'tools', exe('wasmtime'));
        if (fs.existsSync(bundled)) { return bundled; }
    }
    const home = path.join(os.homedir(), '.wasmtime', 'bin', exe('wasmtime'));
    if (fs.existsSync(home)) { return home; }
    const dirs = (process.env.PATH ?? '').split(path.delimiter);
    for (const d of dirs) {
        const p = path.join(d, exe('wasmtime'));
        if (fs.existsSync(p)) { return p; }
    }
    return undefined;
}

// ---- projects ---------------------------------------------------------------

/// The manifest that owns the active file (walking up), else the first one in
/// the workspace.
async function currentProject(): Promise<string | undefined> {
    const active = vscode.window.activeTextEditor?.document.uri.fsPath;
    if (active) {
        let dir = path.dirname(active);
        for (;;) {
            const found = fs.readdirSync(dir).filter(f => f.endsWith('.fppproj'));
            if (found.length > 0) { return path.join(dir, found[0]); }
            const up = path.dirname(dir);
            if (up === dir) { break; }
            dir = up;
        }
    }
    const found = await vscode.workspace.findFiles('**/*.fppproj', '**/node_modules/**', 1);
    return found.length > 0 ? found[0].fsPath : undefined;
}

function shellTask(name: string, command: string, cwd: string): vscode.Task {
    const task = new vscode.Task(
        { type: 'fpp', task: name },
        vscode.TaskScope.Workspace,
        name,
        'fpp',
        new vscode.ShellExecution(command, { cwd }),
        ['$fpp', '$fpp-build'],
    );
    task.group = name === 'build' ? vscode.TaskGroup.Build : undefined;
    return task;
}

async function buildCommand(): Promise<void> {
    const proj = await currentProject();
    if (!proj) {
        void vscode.window.showErrorMessage('F++: no .fppproj found — open a folder with a project, or create one (F++: New Project)');
        return;
    }
    await vscode.tasks.executeTask(shellTask('build', `${cliCommand()} build ${quote(proj)}`, path.dirname(proj)));
}

async function runCommand(): Promise<void> {
    const proj = await currentProject();
    if (!proj) {
        void vscode.window.showErrorMessage('F++: no .fppproj found');
        return;
    }
    const wt = findWasmtime();
    if (!wt) {
        const pick = await vscode.window.showErrorMessage(
            'F++: running a program needs wasmtime. Install it, then run again (or set fpp.wasmtime.path).',
            'Open wasmtime.dev');
        if (pick) { void vscode.env.openExternal(vscode.Uri.parse('https://wasmtime.dev')); }
        return;
    }
    const out = path.join(os.tmpdir(), 'fpp-run-' + path.basename(proj, '.fppproj') + '.wasm');
    const cmd = `${cliCommand()} build ${quote(proj)} -o ${quote(out)} && ${quote(wt)} run -W gc=y,exceptions=y ${quote(out)}`;
    await vscode.tasks.executeTask(shellTask('run', cmd, path.dirname(proj)));
}

/// A console project: a manifest and one source file. `fpp new` makes the
/// BROWSER kind (page, glue, wasm) and is offered beside it.
async function newProjectCommand(): Promise<void> {
    const kind = await vscode.window.showQuickPick(
        [{ label: 'Console', description: 'a program run with wasmtime (F++: Run)' },
         { label: 'Browser', description: 'a page with the compiled module (`fpp new`)' }],
        { placeHolder: 'Kind of project' });
    if (!kind) { return; }
    const name = await vscode.window.showInputBox({
        prompt: 'Project name',
        validateInput: v => /^[A-Za-z][A-Za-z0-9_.-]*$/.test(v) ? undefined : 'letters, digits, _ . - (starting with a letter)',
    });
    if (!name) { return; }
    const parent = await vscode.window.showOpenDialog({ canSelectFolders: true, canSelectFiles: false, openLabel: 'Create here' });
    if (!parent || parent.length === 0) { return; }
    const dir = path.join(parent[0].fsPath, name);
    if (fs.existsSync(dir)) {
        void vscode.window.showErrorMessage(`F++: ${dir} already exists`);
        return;
    }
    if (kind.label === 'Console') {
        fs.mkdirSync(dir, { recursive: true });
        fs.writeFileSync(path.join(dir, `${name}.fppproj`), `name ${name}\nsrc  main.fpp\n`);
        const mod = name.replace(/[^A-Za-z0-9_]/g, '_');
        fs.writeFileSync(path.join(dir, 'main.fpp'),
            `module ${mod[0].toUpperCase()}${mod.slice(1)}\n\nlet greet (who : string) = "Hello, " + who + "!"\n\nprintfn "%s" (greet "F++")\n`);
    } else {
        cp.execSync(`${cliCommand()} new ${quote(name)}`, { cwd: parent[0].fsPath });
    }
    await vscode.commands.executeCommand('vscode.openFolder', vscode.Uri.file(dir), { forceNewWindow: false });
}

async function clearCachesCommand(): Promise<void> {
    await client?.sendRequest('workspace/executeCommand', { command: 'fpp.clearCaches', arguments: [] });
    cp.exec(`${cliCommand()} cache clear`, () => { /* best effort */ });
    void vscode.window.showInformationMessage('F++: caches cleared — every file is being checked from scratch');
}

// ---- activation -------------------------------------------------------------

export async function activate(context: vscode.ExtensionContext) {
    extensionRoot = context.extensionPath;

    const clientOptions: LanguageClientOptions = {
        documentSelector: [{ scheme: 'file', language: 'fpp' }],
        synchronize: {
            // the manifest fixes the compile order, so a change to it
            // invalidates everything the server believes
            fileEvents: vscode.workspace.createFileSystemWatcher('**/*.fppproj'),
        },
        outputChannelName: 'F++',
    };

    client = new LanguageClient('fpp', 'F++ Language Server', serverOptions(), clientOptions);
    await client.start();
    context.subscriptions.push({ dispose: () => { void client?.stop(); } });

    context.subscriptions.push(
        vscode.commands.registerCommand('fpp.restartServer', async () => { await client?.restart(); }),
        vscode.commands.registerCommand('fpp.build', buildCommand),
        vscode.commands.registerCommand('fpp.run', runCommand),
        vscode.commands.registerCommand('fpp.newProject', newProjectCommand),
        vscode.commands.registerCommand('fpp.clearCaches', clearCachesCommand),
        // `fpp: build` / `fpp: run` in the task list, so a keybinding or
        // tasks.json can name them
        vscode.tasks.registerTaskProvider('fpp', {
            provideTasks: async () => {
                const proj = await currentProject();
                if (!proj) { return []; }
                const cwd = path.dirname(proj);
                const tasks = [shellTask('build', `${cliCommand()} build ${quote(proj)}`, cwd)];
                const wt = findWasmtime();
                if (wt) {
                    const out = path.join(os.tmpdir(), 'fpp-run-' + path.basename(proj, '.fppproj') + '.wasm');
                    tasks.push(shellTask('run', `${cliCommand()} build ${quote(proj)} -o ${quote(out)} && ${quote(wt)} run -W gc=y,exceptions=y ${quote(out)}`, cwd));
                }
                return tasks;
            },
            resolveTask: () => undefined,
        }),
    );
}

function quote(p: string): string {
    return /[\s"'&|;]/.test(p) ? `"${p.replace(/"/g, '\\"')}"` : p;
}

export function deactivate(): Thenable<void> | undefined {
    return client?.stop();
}
