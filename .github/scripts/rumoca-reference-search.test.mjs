import assert from 'node:assert/strict';
import { gzipSync } from 'node:zlib';
import test from 'node:test';

// Keep the index request pending while the real reference module handles input.
test('reference search ranks exact paths before truncation and replays pending input', async t => {
  class Element extends EventTarget {
    children = [];
    value = '';
    append(...nodes) { this.children.push(...nodes); }
    replaceChildren(...nodes) { this.children = nodes; }
  }
  const elements = new Map();
  function element(id) {
    if (!elements.has(id)) elements.set(id,new Element());
    return elements.get(id);
  }
  const index = Promise.withResolvers(), requested = Promise.withResolvers();
  const path = 'modelica/Rumoca/Compute/package.mo';
  const pkg = 'Rumoca.Compute.Identification';
  const rows = Array.from({length:40},(_,i) => ({id:pkg+'.Item'+i,description:'Linear fit',path}));
  rows.push({id:pkg,description:'Fitting',path},{id:'Rumoca.Identification',description:'Also fitting',path});
  // A missing class must leave the index usable even when the page has no article.
  const globals = {
    document:{getElementById:element,querySelector:element,createElement:() => new Element()},
    window:new EventTarget(),location:{search:'?version=v1&class=Rumoca.Missing'},Option:Element,
    fetch:async url => {
      if (url === 'versions.json') return Response.json([{name:'v1',revision:'one',documentation:'v1'}]);
      if (url === 'ref/one.json') return Response.json([path]);
      assert.equal(url,'v1/index.json.gz');
      requested.resolve();
      return index.promise;
    },
  };
  for (const [name,value] of Object.entries(globals)) {
    const previous = Object.getOwnPropertyDescriptor(globalThis,name);
    Object.defineProperty(globalThis,name,{value,configurable:true});
    t.after(() => previous ? Object.defineProperty(globalThis,name,previous) : delete globalThis[name]);
  }
  const input = element('class-search'), list = element('class-matches');
  const links = () => list.children.flatMap(li => li.children.map(a => a.textContent));
  function type(value) {
    input.value = value;
    input.dispatchEvent(new Event('input'));
  }
  const page = import('../../packages/model-browser/reference.mjs');
  await requested.promise;
  type('Item1');
  type(' '+pkg.toUpperCase()+' ');
  const pending = list.hidden;
  index.resolve(new Response(gzipSync(JSON.stringify(rows))));
  await page;
  assert.equal(pending,true);
  assert.equal(links().length,30);
  assert.equal(links()[0],pkg);
  assert.equal(list.children[0].children[0].href,'reference.html?version=v1&class='+pkg);
  assert.equal(list.children.at(-1).textContent,'Showing 30 of 41 matches');
  type('Identification');
  assert.deepEqual(links().slice(0,3),[pkg,'Rumoca.Identification',pkg+'.Item0']);
  const version = element('doc-version');
  version.value = 'v2';
  version.dispatchEvent(new Event('change'));
  assert.deepEqual(links(),[]);
  assert.equal(location.href,'reference.html?version=v2&class=Rumoca.Missing');
  window.dispatchEvent(Object.assign(new Event('pageshow'),{persisted:true}));
  assert.equal(version.value,'v1');
  assert.deepEqual(links().slice(0,3),[pkg,'Rumoca.Identification',pkg+'.Item0']);
  type('linear FIT');
  assert.deepEqual(links(),rows.slice(0,30).map(row => row.id));
  type('linear item');
  assert.deepEqual(links(),[]);
  type(' ');
  assert.equal(list.hidden,true);
});
