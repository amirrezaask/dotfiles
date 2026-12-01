import test from 'node:test';
import assert from 'node:assert/strict';
import { changes, type Snapshot } from './feed.ts';
const baseline: Snapshot = { phase: 'ready', byId: { a: { id: 'a', displayTitle: 'Real session', updatedAt: 12, running: false } } };
test('initial activity retains its Harness timestamp; identical snapshots add nothing', () => {
  assert.deepEqual(changes(undefined, baseline, 40)[0], { time: 12, label: 'Session activity', detail: 'Real session' });
  assert.deepEqual(changes(baseline, baseline, 50), []);
});
test('observed status change uses observation time, not earlier catalog recency', () => {
  assert.deepEqual(changes(baseline, { ...baseline, byId: { a: { ...baseline.byId.a, running: true } } }, 60), [{ time: 60, label: 'Session running', detail: 'Real session' }]);
});
