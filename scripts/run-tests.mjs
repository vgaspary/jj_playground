import { createRequire } from "module";
import path from "path";

const require = createRequire(import.meta.url);
const { Elm } = require(path.resolve("build/test-runner.js"));

const app = Elm.TestRunner.init();

app.ports.reportResults.subscribe((payload) => {
  const { passed, total, results } = payload;
  for (const r of results) {
    const mark = r.passed ? "PASS" : "FAIL";
    console.log(`[${mark}] ${r.name}${r.passed ? "" : " — " + r.detail}`);
  }
  console.log(`\n${passed}/${total} tests passed.`);
  process.exit(passed === total ? 0 : 1);
});
