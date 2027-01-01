import test from "node:test";
import assert from "node:assert/strict";

import { testParameters } from "../src/modules/test_parameters.js";

const read = (address) => testParameters(new URL(address)).get("rumoca_smoke");

test("the local machine may drive the playground through its address", () => {
  assert.equal(read("http://127.0.0.1:8080/rumoca/?rumoca_smoke=1"), "1");
  assert.equal(read("http://localhost:8080/?rumoca_smoke=1"), "1");
  assert.equal(read("http://[::1]:8080/?rumoca_smoke=1"), "1");
});

test("a published page ignores test parameters", () => {
  assert.equal(read("https://example.org/rumoca/?rumoca_smoke=1"), null);
  assert.equal(read("https://localhost.example.org/?rumoca_smoke=1"), null);
  assert.equal(read("https://127.0.0.1.example.org/?rumoca_smoke=1"), null);
});
