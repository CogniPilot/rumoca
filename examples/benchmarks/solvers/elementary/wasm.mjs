// Send only integer encodings across the JS boundary. The Wasm module has
// no host math imports, and all operations are compiled from the Rust catalogue.
import { readFileSync } from "node:fs";

const bytes = readFileSync(process.argv[2]);
const { instance } = await WebAssembly.instantiate(bytes, {});
const { evaluate } = instance.exports;
const batches = JSON.parse(readFileSync(0, "utf8"));
const results = batches.map((rows, index) => rows.map(([a, b, c]) =>
    BigInt.asUintN(64, evaluate(index, BigInt(a), BigInt(b), BigInt(c))).toString()
));
process.stdout.write(JSON.stringify(results));
