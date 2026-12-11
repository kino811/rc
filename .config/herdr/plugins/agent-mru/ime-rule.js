// agent-mru event hook (pane.focused): set the Windows IME by what runs in the focused pane.
//   agent claude (agent sessions) -> Korean;  terminal Emacs -> English (Emacs has its own input
//   method, C-\);  anything else -> untouched. Emacs panes are found by the pane title: an
//   emacs-q pane's foreground process is cmd.exe (Emacs is its child), titled "cmd.exe - emacs-q".
// herdr's prefix IME switch (switch_ascii_input_source_in_prefix) toggles the IME around
// prefix actions and can leave it off after a tab/workspace switch, so this waits 0.5 s,
// applies the rule, and checks again 0.4 s later.
//   node ime-rule.js --pane w1:p3 --dry-run   prints the decision only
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
  if (fs.existsSync(helper)) return true;
  try {   // first use on this machine: compile ime-mode.cs with Windows PowerShell's Add-Type
    fs.mkdirSync(stateDir, { recursive: true });
    const src = path.join(__dirname, 'ime-mode.cs').replace(/'/g, "''");
    execFileSync('powershell', ['-NoProfile', '-NonInteractive', '-Command',
      `Add-Type -TypeDefinition (Get-Content -Raw '${src}') -OutputType ConsoleApplication ` +
      `-OutputAssembly '${helper.replace(/'/g, "''")}' -ReferencedAssemblies System.dll`], { stdio: 'ignore' });
  } catch (e) { log(`build failed: ${e.message}`); }
  return fs.existsSync(helper);
}

const stillFocused = () => {
  if (dryRun) return true;
  try { return JSON.parse(fs.readFileSync(path.join(stateDir, 'mru.json'), 'utf8'))[0] === pane; } catch { return true; }
};

if (!dryRun) sleep(500);
if (!stillFocused()) process.exit(0);

let agent = '', title = '', names = [];
try {
  const p = JSON.parse(execFileSync(herdr, ['pane', 'get', pane], { encoding: 'utf8' })).result.pane;
  agent = p.agent || ''; title = p.terminal_title_stripped || p.terminal_title || '';
  if (!agent) {
    const info = JSON.parse(execFileSync(herdr, ['pane', 'process-info', '--pane', pane], { encoding: 'utf8' }));
    names = (info.result.process_info.foreground_processes || []).map(x => x.name || x.argv0 || '');
  }
} catch { process.exit(0); }
let want = null;
if (/^claude/i.test(agent)) want = 'ko';
else if (names.some(n => /^emacs/i.test(n)) || /\bemacs(-q)?\s*$/i.test(title)) want = 'en';
const names_ = agent ? [agent] : names.concat(title ? [`title:${title}`] : []);
if (!want || dryRun) { if (dryRun) console.log(JSON.stringify({ pane, what: names_, mode: want })); process.exit(0); }
if (!ensureHelper()) process.exit(0);

const run = (...a) => { try { return execFileSync(helper, a, { encoding: 'utf8' }).trim(); } catch (e) { return `exit ${e.status}`; } };
const first = run('set', want);
sleep(400);
const again = stillFocused() ? run('set', want) : 'moved';
log(`${pane} [${names_.join(',')}] -> ${want}: ${first} / ${again}`);
