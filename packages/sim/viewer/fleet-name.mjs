import {validRoomName} from './vendor/names.js';

const storageKey = 'ocean-player-name';
const namePattern = /^[\p{L}\p{N}][\p{L}\p{M}\p{N} .'’_-]*$/u;

// Empty restores the numbered label. Undefined means the value was rejected.
export function playerDisplayName(value) {
  if (typeof value !== 'string' || value.length > 64 || /[\p{Cc}\p{Cf}]/u.test(value)) return;
  const name = value.normalize('NFKC').trim().replace(/\s+/gu, ' ');
  if (!name) return '';
  if ([...name].length > 24 || !namePattern.test(name) || !validRoomName(name)) return;
  if (!validRoomName(name.replace(/[ .'’_-]/g, ''))) return;
  return name;
}

export function storedPlayerName() {
  try { return playerDisplayName(localStorage.getItem(storageKey)) ?? ''; }
  catch { return ''; }
}

export function bindPlayerName(input, apply) {
  input.value = storedPlayerName();
  input.oninput = () => input.setCustomValidity(playerDisplayName(input.value) === undefined
    ? 'Choose a different player name. Use up to 24 letters, numbers, or common punctuation.' : '');
  return () => {
    input.oninput();
    if (!input.reportValidity()) return false;
    const name = playerDisplayName(input.value);
    input.value = name;
    try { localStorage.setItem(storageKey, name); } catch {}
    apply?.(name);
    return true;
  };
}
