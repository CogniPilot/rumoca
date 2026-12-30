import {browserWidgets as gui, browserChoices} from './gui-browser.mjs';

const byId = id => document.getElementById(id);
const compare = new Intl.Collator('en', {numeric:true, sensitivity:'base'}).compare;

function field(widget) {
  const label = document.createElement('label');
  label.textContent = widget.label;
  const control = document.createElement(widget.role === 'search' ? 'input' : 'select');
  control.id = widget.id;
  if (widget.role === 'search') {
    control.type = 'search';
    control.placeholder = widget.activeLabel;
  } else {
    for (const choice of browserChoices.filter(c => c.owner === widget.choiceSource)) {
      control.add(new Option(choice.label, choice.value));
    }
    control.value = widget.initialValue ?? '';
  }
  label.append(control);
  byId('tools').append(label);
  return control;
}

function recording(track) {
  const row = document.createElement('article');
  row.className = 'recording';
  const details = document.createElement('div');
  const title = document.createElement('h2');
  title.textContent = track.title;
  const tags = track.tags ?? (track.genre ? [track.genre] : []);
  const badge = document.createElement('span');
  badge.className = 'recording-tags';
  badge.textContent = tags.join(' · ');
  const credit = document.createElement('a');
  credit.href = track.source;
  credit.textContent = track.artist + ' · ' + track.license;
  details.append(badge,title,credit);
  const player = document.createElement('audio');
  player.controls = true;
  player.preload = 'none';
  player.src = 'audio/' + track.file;
  player.setAttribute('aria-label', track.title);
  const uri = document.createElement('code');
  uri.textContent = track.uri;
  row.append(details, player, uri);
  const text = [track.title,track.artist,track.license,track.uri,...tags].join(' ').toLowerCase();
  return {track, tags, text, row, player};
}

function audioLibrary(tracks) {
  const list = byId('recordings'), clear = byId('clearFilters');
  const kind = field(gui.audioKind), search = field(gui.audioSearch), tag = field(gui.tag);
  const groups = new Map();
  for (const widget of [gui.musicOrder,gui.effectOrder]) {
    const folder = widget.requiresService;
    const rows = tracks.filter(t => t.file.startsWith(folder+'/')).map(recording);
    const tags = [...new Set(rows.flatMap(r => r.tags))].sort(compare);
    const order = field(widget);
    order.onchange = refreshOrder;
    groups.set(folder,{order,rows,tags,query:'',selected:''});
  }
  let active;
  function selectGroup() {
    if (active) {
      active.query = search.value;
      active.selected = tag.value;
      for (const {player} of active.rows) if (!player.paused) player.pause();
    }
    active = groups.get(kind.value);
    for (const group of groups.values()) group.order.parentElement.hidden = group !== active;
    search.value = active.query;
    tag.replaceChildren(new Option(gui.tag.activeLabel,''),...active.tags.map(t => new Option(t,t)));
    tag.value = active.selected;
    list.replaceChildren();
    refreshOrder();
  }
  function refreshOrder() {
    const {rows,order} = active, key = order.value;
    rows.sort((a,b) => compare(a.track[key] ?? '', b.track[key] ?? '') || compare(a.track.title,b.track.title));
    for (const [index,{row}] of rows.entries()) {
      // Keep the player's position and playback state when sorting.
      if (!row.parentNode) list.append(row);
      else if (list.moveBefore) list.moveBefore(row,null);
      else row.style.order = index;
    }
    refresh();
  }
  function refresh() {
    const terms = search.value.trim().toLowerCase().split(/\s+/);
    let count = 0;
    for (const {row,tags,text,player} of active.rows) {
      row.hidden = (!!tag.value && !tags.includes(tag.value)) || !terms.every(term => text.includes(term));
      if (row.hidden && !player.paused) player.pause();
      if (!row.hidden) count++;
    }
    byId('count').textContent = count ? count+' '+(count===1 ? gui.audioCount.label : gui.audioCount.activeLabel)
      : gui.recordings.activeLabel;
    clear.hidden = !(tag.value || terms[0]);
  }
  clear.textContent = gui.clearFilters.label;
  clear.onclick = () => {search.value = tag.value = ''; refresh(); search.focus();};
  search.oninput = tag.onchange = refresh;
  kind.onchange = selectGroup;
  selectGroup();
}

byId('browserTitle').textContent = gui.libraryNav.label;
byId('heading').textContent = gui.sounds.label;
byId('audioCredits').href = gui.audioCredits.href;
byId('audioCredits').textContent = gui.audioCredits.label;
try {
  const response = await fetch('audio/index.json');
  if (!response.ok) throw Error(response.status);
  audioLibrary(await response.json());
} catch {
  byId('count').textContent = gui.audioError.label;
}
