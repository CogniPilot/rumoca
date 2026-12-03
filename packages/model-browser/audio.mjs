const container = document.getElementById('recordings');
try {
  const response = await fetch('audio/index.json');
  if (!response.ok) throw Error(response.status);
  const tracks = await response.json();
  for (const group of ['Music', 'Effects']) {
    const heading = document.createElement('h2');
    heading.textContent = group;
    container.append(heading);
    for (const track of tracks.filter(track => track.file.startsWith(group + '/'))) {
      const row = document.createElement('article');
      row.className = 'recording';
      const title = document.createElement('h3');
      title.textContent = track.title;
      const credit = document.createElement('a');
      credit.href = track.source;
      credit.textContent = track.artist + ' · ' + track.license;
      const player = document.createElement('audio');
      player.controls = true;
      player.preload = 'none';
      player.src = 'audio/' + track.file;
      player.setAttribute('aria-label', track.title);
      const uri = document.createElement('code');
      uri.textContent = track.uri;
      row.append(title, credit, player, uri);
      container.append(row);
    }
  }
} catch {
  container.textContent = 'The audio library could not be loaded.';
}
