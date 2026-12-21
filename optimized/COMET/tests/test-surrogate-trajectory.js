// From the package root, run node --test tests/test-surrogate-trajectory.js
const test = require('node:test');
const assert = require('node:assert/strict');
const trajectory = require('../shiny_app/surrogate_trajectory.js');

const keys = ['weight', 'fixed'];
const row = (step, phase, id, weight, mortality, status = 'Within cap') =>
  ({step, phase, id, weight, fixed: 0.05, mortality, status, title: phase});

test('each new candidate contributes once, regardless of later replications', () => {
  const {batch, draw, best} = trajectory([
    row(1, 'Baseline', 'default', 0.1, 14),
    row(2, 'Initial', 'a', 0.125, 13),
    row(2, 'Initial', 'b', 0.375, 12, 'Over cap'),
    row(3, 'Surrogate', 'c', 0.25, 12.5),
    row(3, 'Surrogate', 'd', 0.25, 11, 'Uncertain'),
    row(4, 'Surrogate', 'e', 0.125, 12.8),
    row(5, 'Shortlist', 'a', 0.125, 13),
    row(6, 'Adaptive', 'c', 0.25, 13.5),
    row(7, 'Validation', 'a', 0.125, 12)
  ], keys);
  assert.deepEqual(draw.map(p => p.row.id), ['a','b','c','d','e']);
  assert.deepEqual(batch.map(g => g.first), [0,2,4]);
  assert.deepEqual(batch[0].low, [0.125,0.05]);
  assert.deepEqual(batch[0].high, [0.375,0.05]);
  assert.deepEqual(batch.map(g => g.values), [[0.25,0.05],[0.25,0.05],[0.125,0.05]]);
  assert.deepEqual(best.map(p => p.row.id), ['a','c','c']);
  assert.deepEqual(best.map(p => p.values), [[0.125,0.05],[0.25,0.05],[0.25,0.05]]);
});

test('the chart leaves gaps when no policy passed, including a zero-batch run', () => {
  const initial = [row(2, 'Initial', 'a', 0, 12, 'Uncertain'),
                   row(2, 'Initial', 'b', 0.25, 11, 'Over cap')];
  const {best, batch} = trajectory(initial, keys);
  assert.equal(batch.length, 1);
  assert.equal(batch[0].low[0], 0);
  assert.deepEqual(best[0].values, [null,null]);
  const later = trajectory([...initial, row(3, 'Surrogate', 'c', 0, 11)], keys);
  assert.deepEqual(later.best.map(p => p.values), [[null,null],[0,0.05]]);
});
