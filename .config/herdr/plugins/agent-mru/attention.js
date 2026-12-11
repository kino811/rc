// agent-mru action: focus an agent that waits for the user, even after its toast is gone
// (herdr's open_notification_target only follows a visible toast).
//   blocked (needs input) first, then done (finished, not seen yet), most recent completion
//   first, which is usually the agent a visible toast is about (herdr has no API to read the
//   toast); the focused pane is skipped. Focusing marks it seen, so pressing again goes to the
//   next one.
//   Nothing waiting: a short toast says so.
//   node attention.js [--dry-run]   prints the choice instead of focusing it
const { execFileSync } = require('child_process');
const herdr = process.env.HERDR_BIN_PATH || 'herdr';
const dryRun = process.argv.includes('--dry-run');

const agents = JSON.parse(execFileSync(herdr, ['agent', 'list'], { encoding: 'utf8' })).result.agents;
const rank = { blocked: 0, done: 1 };
const waiting = agents
  .filter(a => a.agent_status in rank && !a.focused)
  .sort((a, b) => rank[a.agent_status] - rank[b.agent_status] || (b.completion_seq || 0) - (a.completion_seq || 0));
const target = waiting[0];

if (dryRun) {
  console.log(JSON.stringify({ target: target ? target.pane_id : null,
    waiting: waiting.map(a => `${a.pane_id}:${a.agent_status}:${a.completion_seq}`) }));
  process.exit(0);
}
if (target) execFileSync(herdr, ['agent', 'focus', target.pane_id], { stdio: 'ignore' });
else execFileSync(herdr, ['notification', 'show', 'No agent waiting', '--sound', 'none'], { stdio: 'ignore' });
