// Use belenios_jslib.js like a voting booth does, to create a ballot. Run
// by check.sh.

"use strict";

const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const vm = require("node:vm");

const [jslib, electionFile, credentialsFile, ballotFile] =
  process.argv.slice(2);
const election = fs.readFileSync(electionFile, "utf8").trim();
const credential = JSON.parse(fs.readFileSync(credentialsFile, "utf8")).voter;

// One answer per question of the election built by check.sh
const choices = [
  [1, 0], // homomorphic, without blank vote
  [0, 0, 1], // homomorphic, the first item is the blank vote
  [2, 1, 3, 1], // majority judgment
  [1, 3, 2, 0, 0], // STV
  [
    [0, 0, 0],
    [1, 1],
    [0, 0, 0, 0],
  ], // lists, the first item of each list is the list itself
];

const fingerprint = (x) =>
  crypto.createHash("sha256").update(x).digest("base64").replace("=", "");

async function main() {
  // Load the library like a <script> element, with the few parts of the
  // browser it needs
  globalThis.window = globalThis;
  globalThis.document = {};
  globalThis.navigator ??= {}; // missing in Node.js < 21
  globalThis.require = require;
  vm.runInThisContext(fs.readFileSync(jslib, "utf8"));

  // belenios.init is only needed for translations and requests
  const engine = belenios.createEngine();
  engine.setElection(election);
  assert.equal(engine.getFingerprint(), fingerprint(election));

  await assert.rejects(engine.setCredential("x"), {
    name: "Error",
    code: "INVALID_CREDENTIAL",
  });
  await engine.setCredential(credential);

  const { ballot, tracker } = await engine.encryptBallot(choices);
  assert.equal(tracker, fingerprint(ballot));
  fs.writeFileSync(ballotFile, ballot);
}

main().catch((e) => {
  console.error(e);
  process.exit(1);
});
