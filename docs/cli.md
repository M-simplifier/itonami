# From a resident ID to a scene

Run the examples from the repository root with the CLI on PATH. In a Windows ZIP use `.\itonami.exe`. In a source checkout use `cabal run itonami --` followed by the command and arguments. Input files are UTF-8. A single JSON input can be `-` to read standard input, except in server mode. A successful command writes JSON and a newline, apart from help and version. A command error writes a diagnostic to stderr and exits unsuccessfully.

## Find a moment

```sh
itonami check examples/bellwater.json
itonami roster examples/bellwater.json --offset 1 --limit 2
itonami inspect examples/bellwater.json ivo
itonami run examples/bellwater.json 120
itonami find examples/bellwater.json 120 --listener ivo --verb ring-bell
itonami discover examples/bellwater.json 360 blocks
itonami explain examples/bellwater.json ivo 38
```

A run of length 120 covers ticks 0 through 119. `find` filters by `--who`, `--listener`, `--verb`, `--place` (either endpoint) or `--status ok|blocked`. `roster`, `find` and `discover` return `count` before pagination, `offset` and `items`. Use `--offset` and `--limit` to page through results. The default limit is 50 and the maximum is 1,000. [Discovery](discovery.md) finds routes, private stays, repeated refusals and direct reads.

`explain` shows the options just before the selected tick, the attempted rule if any, and up to 100 recent events from its recorded dependency chain. It follows the previous action, personal tests and shared requirements. A failed requirement can still have a chain. Options report time, place and personal obstacles before resolution. A lower priority or a scarce resource can still prevent an apparently available action.

## Change one input

```sh
itonami apply examples/bellwater.json examples/delay.json my-draft.json
itonami compare examples/bellwater.json 120 my-draft.json
itonami explore examples/bellwater.json 120 ivo answer-bell examples/variants.json
itonami review examples/bellwater.json 120 read-through.html my-draft.json --who ivo --time 38
```

`apply` and `review` need a new filename. A review is a self-contained HTML file with the project, its trace and an optional second version. Both inputs are included in full. Choose material suitable for the recipient. The optional focus parameters select a person and a tick in the original.

An edit file contains an ordered array of changes.

```json
[
  {"path":["residents","mara","rules","carry-flour","duration"],"was":12,"value":26}
]
```

Paths use field names and stable IDs for residents, places and rules. The input is the normalized [project](format.md), with defaults filled in. The optional `was` checks the prior JSON value exactly, including field order in an object. Prefer a scalar guard. An unguarded final object key may be new. To change membership or edit an array without IDs, replace the array as a value. Each edit sees earlier edits in the same array. Validation happens on the whole result, so a failed guard or bad reference leaves the original untouched and creates no output.

`compare` returns the first different event, residents whose histories or final state differ, changed final world facts and blocked counts. `explore` takes up to 128 edit arrays, each applied independently to the original, and reports the first successful action per variant or `null`. An empty edit array tests the original. See the [four alternatives](../examples/variants.json).

## Check a performance

```sh
itonami model examples/figure/lantern.glb
itonami voice examples/voice/ferry-answer.wav
itonami performance examples/figure/lantern.json examples/figure/lantern.glb 0.5 examples/voice/ferry-answer.wav
```

The final command samples an action at elapsed seconds. Omit the WAV argument for a silent recipe. [Performance guide](performance.md)

## Connect an assistant over stdio

Start `itonami mcp /absolute/path/to/town.json`. Configure the client with an absolute executable path and two arguments, `mcp` and the project path. Each process loads one project at startup. Restart it to pick up edits. The server exposes no file writes, shell commands or network requests. It returns the project content to its client. Choose a client and sharing policy appropriate for the work.

The transport is one UTF-8 JSON-RPC message per line, with a 1 MiB request limit. The adapter accepts protocol metadata for `2026-07-28`, or an initialize handshake for `2025-11-25` and `2025-06-18`. A sample exchange from the client side follows.

```jsonl
{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-11-25","capabilities":{},"clientInfo":{"name":"reader","version":"1"}}}
{"jsonrpc":"2.0","method":"notifications/initialized"}
{"jsonrpc":"2.0","id":2,"method":"tools/list"}
{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"discover","arguments":{"kind":"reads","who":"mara","limit":3}}}
{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"explain","arguments":{"who":"ivo","time":38}}}
```

Tool names are `inspect`, `roster`, `find`, `discover`, `explain`, `preview_edits`, `compare` and `explore`. Pass named JSON arguments as listed by `tools/list`. Time horizons default to one period. `preview_edits` returns the complete edited project in memory. `compare` takes `edits` on the loaded original, and `explore` takes `variants`, `who` and `verb`. The tool result contains structured content and a text rendering. Check `isError` before using it. Use the CLI to turn a chosen result into a file.
