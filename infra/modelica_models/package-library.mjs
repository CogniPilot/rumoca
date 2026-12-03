import { execFileSync } from 'node:child_process';
import { resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const [version, directory] = process.argv.slice(2);
if (!directory || !/^[\w.-]+$/.test(version)) throw Error('Expected a version and an output directory');
const name = 'rumoca-library-' + version;
execFileSync('git', ['archive', '--format=zip', '--prefix=' + name + '/', '--add-file=LICENSE', '--add-file=NOTICE', '-o', resolve(directory, name + '.zip'), 'HEAD:modelica'], {
  cwd: fileURLToPath(new URL('../../', import.meta.url)),
});
