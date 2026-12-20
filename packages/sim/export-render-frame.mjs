// Write the Modelica RGB buffer as a portable pixmap. There is no rendering here.
import {readFile, writeFile} from 'node:fs/promises';

const [trace, output] = process.argv.slice(2);
if (!trace || !output) throw new Error('Usage: node packages/sim/export-render-frame.mjs TRACE.csv IMAGE.ppm');
const [header, ...frames] = (await readFile(trace, 'utf8')).trim().split(/\r?\n/);
const columns = header.match(/"(?:[^"]|"")*"|[^,]+/g).map(name => name.replace(/^"|"$/g, ''));
const rgb = columns.flatMap((name, index) => {
  const coordinate = name.match(/^rgb\[(\d+),(\d+),([1-3])\]$/);
  return coordinate ? [{row:Number(coordinate[1]),col:Number(coordinate[2]),channel:Number(coordinate[3]),index}] : [];
});
const height = Math.max(...rgb.map(cell=>cell.row)), width = Math.max(...rgb.map(cell=>cell.col));
if (!frames.length || rgb.length === 0 || rgb.length !== width*height*3) throw new Error('Incomplete Modelica RGB frame');
const samples = frames.at(-1).split(',').map(Number), bytes = Buffer.alloc(rgb.length);
for (const {row,col,channel,index} of rgb) {
  if (!Number.isFinite(samples[index])) throw new Error('Non-finite Modelica RGB channel');
  bytes[((row-1)*width+col-1)*3+channel-1] = Math.round(255*Math.max(0,Math.min(1,samples[index])));
}
await writeFile(output,Buffer.concat([Buffer.from(`P6\n${width} ${height}\n255\n`),bytes]));
