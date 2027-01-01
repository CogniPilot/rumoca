import test from "node:test";
import assert from "node:assert/strict";

import { createBuildTools } from "../src/modules/assistant/tools/build_tools.js";

function readResults(time, variables) {
  const run = { model: "M", payload: { names: ["h", "v"], allData: [time, time.map(() => 10), time.map((t) => -t)] } };
  const tools = createBuildTools({ host: { readRun: () => run }, docs: {} });
  return tools.find((tool) => tool.name === "read_results").run({ path: "r.json", variables });
}

test("a variable's summary comes from its own values", async () => {
  const { variables } = await readResults([0, 0.5, 1], ["v"]);
  assert.deepEqual(variables, [{ name: "v", first: -0, last: -1, min: -1, max: -0 }]);
});

test("time can be asked for by name", async () => {
  const { variables } = await readResults([0, 0.5, 1], ["time"]);
  assert.deepEqual(variables, [{ name: "time", first: 0, last: 1, min: 0, max: 1 }]);
});

test("an unknown variable gives an error that names it", async () => {
  for (const name of ["hieght", "H", "h ", "v[1]", ""]) {
    const { variables } = await readResults([0, 0.5, 1], [name]);
    assert.deepEqual(variables, [{ name, error: `no such variable: ${name}` }]);
  }
});

test("a long run is summarized", async () => {
  const time = Array.from({ length: 300000 }, (_, index) => index);
  const { variables } = await readResults(time, ["v"]);
  assert.deepEqual(variables, [{ name: "v", first: -0, last: -299999, min: -299999, max: -0 }]);
});
