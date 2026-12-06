---
title: MCP server
nav_order: 18
---

# Leonardo as a tool for an AI assistant (MCP)

The **[Model Context Protocol](https://en.wikipedia.org/wiki/Model_Context_Protocol)** (MCP) is how
a client built on a [large language model](https://en.wikipedia.org/wiki/Large_language_model) —
Claude Desktop, Claude Code, and other assistants — calls external tools. `leonardo-mcp` is a server
that gives such a client Leonardo's [REPL](repl.md): the assistant delegates symbolic and exact or
certified numeric work to it, instead of computing in-model, where language models are unreliable.
Every answer is Leonardo's own: when it cannot compute something it says so with a note, rather than
guessing.

Think of a speaker with an accountant at his elbow: he does the talking, and every figure in the
speech comes from the accountant, who says so when a sum cannot be done instead of inventing one.
The assistant is the speaker and Leonardo the accountant.

![A single-panel cartoon on a town-hall stage. A cheerful orator in a bow tie stands at a wooden podium, one arm raised towards a small seated audience, and reaches down to take a folded slip of paper from a neat accountant in spectacles, who sits at a little desk beside the podium with an old adding machine and a long paper tape. The caption reads: "I'll do the talking. You do the sums."](art/mcp-comic.jpg)

It needs **[JDK](https://en.wikipedia.org/wiki/Java_Development_Kit) 25** (as every Leonardo module
does since 3.9.0, the first release to ship the server) and nothing else: no Python, no
Mathematica. It runs locally, talks to its client over
[standard input and output](https://en.wikipedia.org/wiki/Standard_streams), and opens no network
connection.

## Installing

Each [GitHub Release](https://github.com/lycogrypho/Leonardo/releases) since 3.9.0
carries a runnable [jar](https://en.wikipedia.org/wiki/JAR_(file_format)),
`leonardo-mcp-@MCP_VERSION@.jar`; from a clone, `sbt mcp/assembly` builds the same jar under
`mcp/target`. Where this page writes `<version>`, no release of the server was out when it was
built: put the number of the release you download. Run it over stdio:

```bash
java --sun-misc-unsafe-memory-access=allow -jar leonardo-mcp-@MCP_VERSION@.jar
```

Or straight from Maven Central with [coursier](https://get-coursier.io):

```bash
cs launch it.grypho:leonardo-mcp_3:@MCP_VERSION@ -M it.grypho.scala.leonardo.mcp.leonardoMcp --java-opt --sun-misc-unsafe-memory-access=allow
```

Write `latest.release` in place of the version to always start the newest release: coursier
looks for one at start-up once its cached listing is older than a day (`--ttl 1h` checks more
often). The first start downloads the server and can take longer than a client's connection
timeout, so run the command once in a terminal before adding it to a client.

The `--sun-misc-unsafe-memory-access=allow` option only silences a warning JDK 25 prints about the
Scala 3.3 runtime; the server works the same without it. `--timeout <seconds>` (default 30) bounds
one request.

## Client configuration

A client starts the server as a command. For Claude Desktop, in `claude_desktop_config.json`:

```json
{
  "mcpServers": {
    "leonardo": {
      "command": "java",
      "args": ["--sun-misc-unsafe-memory-access=allow", "-jar", "/path/to/leonardo-mcp-@MCP_VERSION@.jar"]
    }
  }
}
```

For Claude Code: `claude mcp add leonardo -- java --sun-misc-unsafe-memory-access=allow -jar /path/to/leonardo-mcp-@MCP_VERSION@.jar`.
The `java` must be a JDK 25; give its full path if an older one comes first on the `PATH`.

## What the server offers

**Tools.** `evaluate(line)` runs one line of the [REPL](repl.md) on the connection's session, so
assignments (`f := sin(x) + x`) are kept for later lines and every feature is reachable. Typed tools
cover the commonest operations with checked arguments: `simplify`, `derive`, `integrate` (indefinite,
or definite with both bounds), `solve` (which, unlike a bare `solve` line, does not bind the variable)
and `limit`. `scala_value(line)` returns a line's result as Scala source constructing it, to paste into
a program that depends on the library, and `latex(line)` returns it as LaTeX source, without
delimiters, to typeset in a reply or a document.

**Resources.** `leonardo://grammar` is the [cheat sheet](cheatsheet.md), the whole grammar with
examples, for the assistant to read before writing a line; `leonardo://session/script` is the
session's state as a replayable script, what `:save` writes.

**Answers.** The text is the REPL's own answer, notes included. The `names` diagnostics are on, so an
unknown call such as `sqrt(2)` (the grammar has no `sqrt`; it is `2^(1/2)` or `√2`) is reported
rather than read as a product, and a first use of a name is announced. When the answer carries no
note, a second part gives its [LaTeX](https://en.wikipedia.org/wiki/LaTeX); an answer with a note
carries none, since a client showing the formula instead of the text would drop the note; the
`latex` tool gives the formula of any result, with or without a note. A refusal
is an answer like any other — the call unevaluated and the reason — and an assistant should report it
rather than compute the result itself:

```
evaluate("maclaurin(1/x, x, 3)")
→ taylor((1.0 / x), x, 0.0, 3.0)
    note: taylor declined: the coefficient of order 0 is undefined at the centre 0.0
```

Each connection has **one session**, starting empty: what one line assigns, the next can use, and
`exact on` or `precision 10` holds until changed. `scala_value` answers with the import line and an
expression that rebuilds the value with `it.grypho:leonardo`, or says which part of the result has no
Scala form.

**Limits.** Every request runs under the library's work budgets and a wall-clock timeout. A request
that times out is answered at once with an error and the session continues from its state before
that request; the abandoned computation runs on in the background until its budget stops it, since a
computation cannot be interrupted.  While four abandoned computations are still running, a new
request is refused at once with that reason and accepted again as soon as one finishes; if restoring
the session itself does not finish within the timeout, the session starts empty, and the error says so.
Requests are answered one at a time; one that arrives while another is being answered waits its turn,
and its limit counts from its arrival, so if the limit passes while it waits it is refused without
being started.

**Shutting down.** The server exits when its client closes the input. Every request already read is
answered first — a last request with no final newline included — so a client that writes its
requests and closes the stream at once still receives every answer.
