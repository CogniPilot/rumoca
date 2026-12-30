// What a page does when it can't go on: one message with a reload button, and
// drawing loops that stop there.

const byId = id => document.getElementById(id);

// Shows `error` on the page and offers a reload. A page with a start screen
// shows it there. Any other page, and a part of a page that others can do
// without (`part`), gets a panel over the view.
export function showPageError(error, {title = 'The simulator stopped', part = false} = {}) {
  console.error(error);
  const message = error?.message || String(error);
  const screen = !part && byId('startupScreen');
  if (screen) {
    byId('startupTitle').textContent = title;
    byId('startupStatus').textContent = message;
    (byId('startupMeter') ?? byId('startupProgress')).hidden = true;
    screen.hidden = false;
    offerReload(byId('startupRetry'));
    return;
  }
  // The first error is the cause; what follows from it isn't shown.
  if (byId('pageError')) return;
  const panel = document.createElement('section'), heading = document.createElement('strong');
  const text = document.createElement('p'), reload = document.createElement('button');
  panel.id = 'pageError';
  panel.setAttribute('role', 'alert');
  panel.style.cssText = 'position:fixed;z-index:30;left:50%;top:1rem;transform:translateX(-50%);max-width:min(32rem,calc(100% - 2rem));' +
    'padding:1rem;border:1px solid #ffb38a;border-radius:.5rem;background:#102933;color:#e8f3f4;font:15px system-ui,sans-serif';
  text.style.cssText = 'margin:.4rem 0 .8rem;overflow-wrap:anywhere';
  heading.textContent = title;
  text.textContent = message;
  reload.type = 'button';
  reload.textContent = 'Reload';
  panel.append(heading, text, reload);
  document.body.append(panel);
  offerReload(reload);
}

function offerReload(button) {
  button.hidden = false;
  button.onclick = () => location.reload();
  button.focus();
}

// An animation callback that runs `draw` until it throws, and never after. The
// error then goes to `failed`, which stops what else the loop had running and
// shows the error.
export function guardedFrame(draw, failed = showPageError) {
  let stopped = false;
  return time => {
    if (stopped) return;
    try {
      draw(time);
    } catch (error) {
      stopped = true;
      failed(error);
    }
  };
}
