import assert from 'node:assert/strict';
import {test} from 'node:test';
import widgets from '../viewer/gui-actions.mjs';
import {launcher} from '../viewer/gui-launcher.mjs';
import {preferences, section} from '../viewer/session-controls.mjs';

test('Modelica menu hierarchy and renderer options have shared sources', () => {
  assert.deepEqual(section('').map(([id]) => id), ['controls','instruments','settings','menu']);
  assert.equal(widgets.renderer.choiceSource, launcher.renderer.choiceSource);
  assert.equal(launcher.renderer.choiceSource, 'renderers');
  for (const [id, widget] of Object.entries(widgets)) {
    if (widget.role === 'selector' && !widget.choiceSource) {
      assert(widget.choices.some(opt => opt.value === widget.initialValue), id);
    }
  }
});

test('HUD choices and pins restore individually and reset to Modelica defaults', () => {
  const entries = new Map();
  const storage = {
    getItem: key => entries.get(key),
    setItem: (key, value) => entries.set(key, value),
    removeItem: key => entries.delete(key),
  };
  const prefs = preferences(storage);
  prefs.select('sky', 'sunset');
  prefs.select('sky', 'invalid');
  prefs.pin('map');
  const restored = preferences(storage);
  assert.equal(restored.value('sky'), 'sunset');
  assert.equal(restored.pinned('map'), !widgets.map.pinned);
  restored.reset();
  assert.equal(entries.size, 0);
  assert.equal(preferences(storage).value('sky'), widgets.sky.initialValue);
  assert.equal(preferences(undefined).pinned('map'), widgets.map.pinned);
});
