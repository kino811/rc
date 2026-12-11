// agent-mru event hook (pane.focused): set the Windows IME by what runs in the focused pane.
//   agent claude (agent sessions) -> Korean;  terminal Emacs -> English (Emacs has its own input
//   method, C-\);  anything else -> untouched. Emacs panes are found by the pane title: an
//   emacs-q pane's foreground process is cmd.exe (Emacs is its child), titled "cmd.exe - emacs-q".
//   An agent pane running Emacs below the agent (Claude Code's Ctrl+G editor) counts as Emacs.
// herdr's prefix IME switch (switch_ascii_input_source_in_prefix) toggles the IME around
// prefix actions and can leave it off after a tab/workspace switch, so this waits 0.5 s,
// applies the rule, and checks again 0.4 s later.
//   node ime-rule.js --pane w1:p3 --dry-run   prints the decision only
// It never overrides the user: any key or mouse input after the focus change (for example the
// prefix key of the next herdr command, which switches the IME itself) cancels the change.
const t0 = Date.now();
const fs = require('fs'), path = require('path');
const { execFileSync } = require('child_process');
const herdr = process.env.HERDR_BIN_PATH || 'herdr';
const stateDir = process.env.HERDR_PLUGIN_STATE_DIR || __dirname;
const helper = path.join(stateDir, 'ime-mode.exe');
const logFile = path.join(stateDir, 'ime-rule.log');
const argv = process.argv.slice(2);
const dryRun = argv.includes('--dry-run');
const sleep = ms => Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ms);
const log = msg => {
  try {
    if (fs.existsSync(logFile) && fs.statSync(logFile).size > 200000) fs.renameSync(logFile, logFile + '.old');
    fs.appendFileSync(logFile, `${new Date().toISOString()} ${msg}\n`);
  } catch { }
};

let pane = argv.includes('--pane') ? argv[argv.indexOf('--pane') + 1] : null;
if (!pane) { try { pane = JSON.parse(process.env.HERDR_PLUGIN_EVENT_JSON || '{}').data.pane_id; } catch { } }
if (!pane || process.platform !== 'win32') process.exit(0);

function ensureHelper() {
  const srcFile = path.join(__dirname, 'ime-mode.cs');
  const fresh = () => fs.existsSync(helper) && fs.statSync(helper).mtimeMs >= fs.statSync(srcFile).mtimeMs;
  if (fresh()) return true;
  try {   // first use, or ime-mode.cs changed: compile it with Windows PowerShell's Add-Type
    fs.mkdirSync(stateDir, { recursive: true });
    const tmp = `${helper}.${process.pid}.exe`;   // compile aside, then swap in
    execFileSync('powershell', ['-NoProfile', '-NonInteractive', '-Command',
      `Add-Type -TypeDefinition (Get-Content -Raw '${srcFile.replace(/'/g, "''")}') -OutputType ConsoleApplication ` +
      `-OutputAssembly '${tmp.replace(/'/g, "''")}' -ReferencedAssemblies System.dll`], { stdio: 'ignore' });
    fs.renameSync(tmp, helper);
  } catch (e) { log(`build failed: ${e.message}`); }
  return fs.existsSync(helper);
}

const stillFocused = () => {
  if (dryRun) return true;
  try { return JSON.parse(fs.readFileSync(path.join(stateDir, 'mru.json'), 'utf8'))[0] === pane; } catch { return true; }
};

if (!dryRun) sleep(500);
if (!stillFocused()) process.exit(0);

let agent = '', title = '', fg = [];
try {
  const p = JSON.parse(execFileSync(herdr, ['pane', 'get', pane], { encoding: 'utf8' })).result.pane;
  agent = p.agent || ''; title = p.terminal_title_stripped || p.terminal_title || '';
  const info = JSON.parse(execFileSync(herdr, ['pane', 'process-info', '--pane', pane], { encoding: 'utf8' }));
  fg = info.result.process_info.foreground_processes || [];
} catch { process.exit(0); }
const names = fg.map(x => x.name || x.argv0 || '');
const isEmacs = names.some(n => /^emacs/i.test(n)) || /\bemacs(-q)?\s*$/i.test(title);
const isAgent = /^claude/i.test(agent);
if (!isEmacs && !isAgent) { if (dryRun) console.log(JSON.stringify({ pane, names, title, mode: null })); process.exit(0); }
if (!ensureHelper()) process.exit(0);
const run = (...a) => { try { return execFileSync(helper, a, { encoding: 'utf8' }).trim(); } catch (e) { return `exit ${e.status}`; } };
// An agent pane showing Claude Code's Ctrl+G editor (Emacs) is an Emacs pane right now.
// Session started in the pane: the editor runs below the pane's claude process. Background
// session shown in the pane (`claude agents`, `claude attach`, or a normal session's agents
// view opened with Left): it runs below the background host instead, so the screen is checked
// for the editor's temp file ("claude-prompt-<id>.md") - only when some Emacs runs under a
// claude process at all, because reading the screen takes 0.5-2 s.
function editorOnScreen() {
  try {
    const screen = execFileSync(herdr, ['pane', 'read', pane, '--source', 'visible'], { encoding: 'utf8' });
    return /claude-prompt-[0-9a-f-]+\.md/i.test(screen);
  } catch { return false; }
}
const agentEmacs = isAgent && !isEmacs &&
  (fg.some(x => x.pid && run('has-descendant', String(x.pid), 'emacs') === '') ||
   (run('exists-under', 'claude', 'emacs') === '' && editorOnScreen()));
const want = (isEmacs || agentEmacs) ? 'en' : 'ko';
const names_ = (isAgent ? [agent] : []).concat(names, agentEmacs ? ['emacs (child)'] : [], title && !isAgent ? [`title:${title}`] : []);
if (dryRun) { console.log(JSON.stringify({ pane, what: names_, mode: want })); process.exit(0); }

// "quiet since the hook started": input within (now - t0) means the user acted after the focus
// change; the input that caused the focus change itself came before t0.
const quiet = () => String(Math.max(0, Date.now() - t0 - 30));
const first = run('set', want, quiet());
sleep(400);
const again = !stillFocused() ? 'moved' : first.includes('busy') ? 'skipped' : run('set', want, quiet());
log(`${pane} [${names_.join(',')}] -> ${want}: ${first} / ${again}`);
