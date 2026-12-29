import assert from 'node:assert/strict';
import {existsSync, readFileSync} from 'node:fs';
import {posix} from 'node:path';
import {test} from 'node:test';

const read = path => readFileSync(new URL(path,import.meta.url),'utf8');
const rows = read('../../../docs/dev-guide/src/runtime/ocean-gui-checklist.md')
  .split('\n').filter(line => /^\| \d+ \|/.test(line)).map(line => line.split(' | '));

test('the Ocean checklist accounts for each original element exactly once', () => {
  const ids = [...read('../viewer/index.html').matchAll(/\sid="([^"]+)"/g)].map(match => match[1]);
  const covered = [];
  assert.equal(ids.length,540);
  assert.equal(new Set(ids).size,ids.length);
  for (const [number,task,items] of rows) {
    assert.ok(task && items,number);
    for (const item of items.split(/, (?=`)/)) {
      const [first,last=first] = item.replaceAll('`','').split('…');
      if (/^(select|button|canvas|input|a|output|summary) /.test(first)) continue;
      if (first.endsWith('.mjs')) {
        assert.ok(read('../viewer/'+first).length > 0);
        continue;
      }
      const start = ids.indexOf(first), end = ids.indexOf(last);
      assert.ok(start >= 0 && end >= start,item);
      covered.push(...ids.slice(start,end+1));
    }
  }
  assert.deepEqual(covered.sort(),ids.sort());
});

const html = read('../viewer/index.html');
const fields = rows.flatMap(row => row[2].split(/, (?=`)/)).map(item => item.replaceAll('`',''));
const attr = (source,key) => source.match(new RegExp('(?:^|\\s)'+key+'="([^"]*)"'))?.[1];
const text = value => value.replace(/<[^>]*>/g,'').replaceAll('&amp;','&').replace(/\s+/g,' ').trim();

test('every selector includes its original choices or a runtime population check', () => {
  const selects = [...html.matchAll(/<select\b([^>]*)>([\s\S]*?)<\/select>/g)];
  const inventory = selects.map(([,attrs,body]) => {
    const options = [...body.matchAll(/<option\b([^>]*)>(.*?)<\/option>/g)];
    const values = options.map(([,option,label]) => (attr(option,'value') ?? text(label)) || '∅');
    return 'select ' + (attr(attrs,'id') ?? attr(attrs,'aria-label')) + ' · ' + (values.join(' ') || '–');
  });
  assert.equal(selects.length,56);
  assert.deepEqual(fields.filter(key => key.startsWith('select ')), inventory);
});

test('controls without IDs and every expandable section have behavioral checks', () => {
  const inventory = [];
  for (const m of html.matchAll(/<(input|button|canvas|output|a)\b([^>]*)>/g)) {
    const [element,tag,attrs] = m;
    if (attr(attrs,'id')) continue;
    const start = m.index + element.length;
    const key = attr(attrs,'data-camera') ?? attr(attrs,'data-trim-toggle') ??
      attr(attrs,'for') ?? attr(attrs,'value') ?? text(html.slice(start,html.indexOf('</'+tag+'>',start)));
    inventory.push(tag+' '+key);
  }
  assert.deepEqual(fields.filter(key => /^(input|button|canvas|output|a) /.test(key)),inventory);
  const summaries = Array.from(html.matchAll(/<summary\b[^>]*>([\s\S]*?)<\/summary>/g),
    ([,markup]) => 'summary '+text(markup));
  assert.deepEqual(fields.filter(key => key.startsWith('summary ')),summaries);
});

test('every task has independent web and desktop results and a pass needs evidence', () => {
  assert.ok(rows.length >= 253);
  for (const [index,row] of rows.entries()) {
    const [number,, ,web,native] = row;
    assert.equal(Number(number.slice(2)),index+1);
    for (const host of [web,native]) {
      assert.match(host,/^(?:Open|Gap|Partial|Pass)\b/);
      if (host.startsWith('Pass')) assert.match(host,/\[[^\]]+\]\([^)]+\)/,number);
    }
  }
});

const interactiveTag = '(?:button|input|select|textarea|option|output|a|details|summary|label|form)';
const createsControl = new RegExp('createElement\\(\\s*["\\x27]' + interactiveTag +
  '\\b|new Option\\(|<' + interactiveTag + '(?=[\\s>])');
const events = '(?:click|dblclick|input|change|submit|toggle|focus|blur|contextmenu|drag|drop|' +
  'beforeinput|key(?:down|up|press)|wheel|pointer(?:down|up|cancel|move)|mouse(?:down|up|move)|touch(?:start|move|end))';
const handlesInput = new RegExp('(?:addEventListener|\\blisten|\\bon)\\(\\s*(?:[\\w.]+,\\s*)?["\\x27]' +
  events + '\\b|\\.on' + events + '\\s*=');

function interactionModules(entry) {
  const visited = new Set();
  const found = [];
  function visit(name) {
    if (visited.has(name) || name.startsWith('vendor/')) return;
    visited.add(name);
    const file = new URL('../viewer/'+name,import.meta.url);
    if (!existsSync(file)) return; // Generated modules are optional in a source checkout.
    const source = readFileSync(file,'utf8');
    if (createsControl.test(source) || handlesInput.test(source)) found.push(name);
    const dependency = /(?:\bfrom|\bimport\s*\(?|\bnew URL\()\s*["'](\.\.?\/[^"']+\.mjs)["']/g;
    for (const [,relative] of source.matchAll(dependency)) visit(posix.join(posix.dirname(name),relative));
  }
  visit(entry);
  return found;
}

test('input and dynamic control modules in the Ocean import graph have interaction checks', () => {
  const found = interactionModules('ocean-entry.mjs');
  const checks = new Set(rows.slice(200).map(row => row[2].replaceAll('`','')));
  assert.ok(found.length >= 35);
  assert.deepEqual(found.filter(name => !checks.has(name)).sort(),[]);
});
