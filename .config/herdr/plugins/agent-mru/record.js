// agent-mru event hook (pane.focused): keep focused panes in most-recent-first order.
// Every pane is recorded; last-agent.js picks the agents at jump time.
const fs = require('fs'), path = require('path');
const MAX = 50;
let paneId;
try { paneId = JSON.parse(process.env.HERDR_PLUGIN_EVENT_JSON || '{}').data.pane_id; } catch { }
paneId = paneId || process.env.HERDR_PANE_ID;
if (!paneId) process.exit(0);

const dir = process.env.HERDR_PLUGIN_STATE_DIR || __dirname;
const file = path.join(dir, 'mru.json');
fs.mkdirSync(dir, { recursive: true });
let mru = [];
try { mru = JSON.parse(fs.readFileSync(file, 'utf8')); } catch { }
mru = [paneId, ...mru.filter(p => p !== paneId)].slice(0, MAX);
const tmp = `${file}.${process.pid}.tmp`;   // write then rename: concurrent hooks never see half a file
fs.writeFileSync(tmp, JSON.stringify(mru));
fs.renameSync(tmp, file);
