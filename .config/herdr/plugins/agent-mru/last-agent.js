// agent-mru action: focus the most recently visited agent pane other than the current one.
// Pressing it again comes back (the jump itself is recorded by record.js).
//   node last-agent.js [--dry-run]   prints the target instead of focusing it
const fs = require('fs'), path = require('path');
const { execFileSync } = require('child_process');
const herdr = process.env.HERDR_BIN_PATH || 'herdr';
const run = (...args) => JSON.parse(execFileSync(herdr, args, { encoding: 'utf8' }));
const dryRun = process.argv.includes('--dry-run');

const dir = process.env.HERDR_PLUGIN_STATE_DIR || __dirname;
let mru = [];
try { mru = JSON.parse(fs.readFileSync(path.join(dir, 'mru.json'), 'utf8')); } catch { }

let current;
try { current = JSON.parse(process.env.HERDR_PLUGIN_CONTEXT_JSON || '{}').focused_pane_id; } catch { }
if (!current) {
  const ws = run('workspace', 'list').result.workspaces.find(w => w.focused);
  const p = run('pane', 'list').result.panes.find(p => p.focused && (!ws || p.workspace_id === ws.workspace_id));
  current = p && p.pane_id;
}

const agents = new Set(run('agent', 'list').result.agents.map(a => a.pane_id));
const target = mru.find(p => p !== current && agents.has(p));
if (dryRun) { console.log(JSON.stringify({ current, target: target || null, mru: mru.slice(0, 10) })); process.exit(0); }
if (target) execFileSync(herdr, ['agent', 'focus', target], { stdio: 'ignore' });
