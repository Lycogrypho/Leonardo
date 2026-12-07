// Proves the LINKED bundle starts. That is all it does, and it is the one thing a Scala test
// cannot do (issue F_0027, Decision C).
//
// Everything else this script used to check -- every element id App.scala reaches for, the key
// handler, a line round-tripping through Session.step, the plot documents, the latex toggle,
// the settings panel -- is now `web/src/test/scala/web/AppTest.scala`, driven against a fake
// DOM written in Scala.js. Those are properties of the CLASSES, and a suite is a better home
// for them than a hand-rolled `check()` function.
//
// What a suite cannot reach is the artifact a browser actually downloads: `sbt web/test` links
// a *test* bundle and runs it, which says nothing about whether `leonardo-web-opt/main.js`
// loads and exposes its entry point. That matters here more than it usually would, because a
// NoModule export is a lexical `let` rather than a property of globalThis -- so
// `globalThis.leonardoStart` is `undefined` while the bare identifier works, `require()` cannot
// load the file at all, and a page whose feature detection got that wrong would report the
// bundle as missing. Hence `vm.runInThisContext`, which is what a <script> tag does.
//
// The remaining JavaScript in the repository is exactly this file, and the rule is that it
// stays that way: a program here is Scala unless it strictly cannot be.
const fs = require('fs');
const vm = require('vm');

// The bundle `sbt app` assembled, which IS the file a browser downloads: a fixed path the build
// defines (F_0355), so neither the Scala version (F_0023) nor sbt's output layout is spelled here.
// It read the linker's own output under web/target/scala-*/ until sbt 2 moved every target.
const path = 'web/target/app/main.js';
if (!fs.existsSync(path)) throw new Error('no assembled bundle at ' + path + '; run `sbt app`');
vm.runInThisContext(fs.readFileSync(path, 'utf8'));

// A bare identifier, never globalThis.leonardoStart -- see the note above. `typeof` is the one
// operator that does not throw on an undeclared name, so this reports rather than crashes.
const kind = vm.runInThisContext('typeof leonardoStart');
if (kind !== 'function') {
  console.log(`FAIL ${path}\n  leonardoStart is ${kind}, not a function`);
  process.exit(1);
}

const bytes = fs.statSync(path).size;
console.log(`ok   linked bundle starts   -> ${path} (${bytes} bytes), leonardoStart is a function`);
