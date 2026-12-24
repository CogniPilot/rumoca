// USTAR with regular files. Depth and image assets can be written as Blobs
// without copying all recorded frames into a second aggregate byte buffer.
export function sensorArchive(files) {
  const parts = [], text = new TextEncoder();
  for (const [path, content] of files) {
    const bytes = content instanceof Blob ? content : new Blob([content]);
    const header = new Uint8Array(512);
    const field = (start, value) => header.set(text.encode(value), start);
    const octal = (value, width) => value.toString(8).padStart(width - 1, '0') + '\0';
    if (text.encode(path).length >= 100) throw Error('Archive path is too long.');
    field(0,path);
    field(100,'0000644\0');
    field(108,'0000000\0');
    field(116,'0000000\0');
    field(124,octal(bytes.size,12));
    field(136,'00000000000\0');
    field(148,'        ');
    field(156,'0');
    field(257,'ustar\0');
    field(263,'00');
    field(148,octal(header.reduce((sum, item) => sum+item, 0),7) + ' ');
    parts.push(header, bytes, new Uint8Array((512-bytes.size%512)%512));
  }
  parts.push(new Uint8Array(1024));
  return new Blob(parts, {type:'application/x-tar'});
}
