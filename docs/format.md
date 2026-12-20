# Itonami project JSON

An Itonami project describes places, residents, and the rules each resident can attempt. Save it as UTF-8 JSON to open it in the studio or run a rehearsal from the command line.

## Ring a bell and see who hears it

Save this project as `signal.json` and run `itonami run signal.json 4`.

```json
{
  "version": 1,
  "title": "The Landing Bell",
  "period": 12,
  "places": [
    {"id": "quay", "x": 0, "y": 0},
    {"id": "depot", "x": 3, "y": 4}
  ],
  "residents": [
    {"id": "rue", "at": "quay", "rules": [
      {"id": "ring", "at": 2, "effects": [
        {"scope": "say", "key": "bell", "set": 1, "radius": 5}
      ]}
    ]},
    {"id": "ash", "at": "depot", "rules": [
      {"id": "answer", "at": 2, "when": [
        {"key": "bell", "op": "==", "value": 1}
      ], "effects": [
        {"scope": "world", "key": "lantern", "set": 1}
      ]}
    ]}
  ]
}
```

Rue rings at tick 2. Ash is five metres away, so the signal sets `bell` in Ash's memory. At tick 3, Ash reads that memory and answers. The final `facts` includes `"lantern": 1`, and the answer's `causes` includes `[2, "rue", "ring"]`. Change the radius to `4.9` and rerun to see the bell ring with an empty `heard` list. The [Bellwater project](../examples/bellwater.json) adds movement, relationships, and a shared ferry seat.

## Project objects

The required top-level properties are `version` (currently `1`), `period` (ticks per day), `places`, and `residents`. An omitted `title` defaults to `""`, `facts` to `{}`, and `ties` to `[]`.

| Record | Required properties | Optional properties |
| --- | --- | --- |
| Place | `id`, `x`, `y` | `name` defaults to `id`, and `kind` defaults to `"house"`. |
| Resident | `id`, `at` (starting place ID) | `name` defaults to `id`, `color` to `"#C86143"`, `look` to `"cat"`, `memory` to `{}`, and `rules` to `[]`. |
| Tie | `from` (owner resident ID), `to` (other resident ID), `kind` (relationship key), `value` | All properties are required. |
| Rule | `id` | `verb` defaults to `id`, `priority` to `0`, `at` to `0`, `until` to `period`, `duration` to `1`, and `when`, `require`, and `effects` to `[]`. Omit `from` to allow any departure place. Omit `to` to stay at the departure place. |

`facts` and `memory` map keys to integers. Missing keys and ties read as zero. Names and titles are Unicode text. `color` accepts `#RRGGBB`. Coordinates and radii use metres.

Place and resident IDs are each unique within their collection. Rule IDs are unique within their resident's rules. Each initial tie has a unique `(from, to, kind)` combination. IDs and keys, including `kind`, `look`, and `verb`, are case sensitive and match `[A-Za-z][A-Za-z0-9_./-]{0,95}`. References use the exact ID of a declared place or resident. The loader rejects duplicate properties, unknown properties, and explicit `null` values.

A project can contain up to 10,000 residents and 200,000 rules in total. `period` ranges from 1 to 1,000,000. Authored integers range from −1,000,000,000 to 1,000,000,000, with `duration` at least 1. Coordinates range from −1,000,000 to 1,000,000 and radii from 0 to 1,000,000. Coordinates and radii allow fractions.

## How a rule runs

A rule can start in the daily window `[at, until)`, with `0 <= at < until <= period`. At a tick, idle residents decide from the same snapshot. The rule must match the resident's place and all its `when` conditions. A resident selects the eligible rule with the highest `priority`, using its ascending ASCII `id` for ties. Each rule can be attempted once per resident per day.

A condition has `key`, `op`, and `value`. The operators are `==`, `!=`, `<`, `<=`, `>`, and `>=`. A `when` condition reads the acting resident's memory, or its outgoing tie if the condition has a resident `target`. A `require` condition reads a shared fact and uses `key`, `op`, and `value` only.

Proposals resolve by descending priority, then ascending ASCII resident ID. Each proposal checks its `require` conditions against the shared facts at that point in the resolution. For example, a successful resident can take the last seat before the next resident's seat check. A blocked attempt leaves the resident in place, consumes that rule's attempt for the day, and allows another rule to be tried on the next tick.

On success, effects run in array order at the start of the activity. Travel is linear from `from` to `to` over `duration` ticks. The resident can decide again when the activity ends. Memories, facts, and ties persist into the next day.

| Effect `scope` | Example | Result |
| --- | --- | --- |
| `world` | `{"scope":"world","key":"seats","add":-1}` | Change a shared fact. |
| `self` | `{"scope":"self","key":"joy","set":9}` | Change the acting resident's memory. |
| `tie` | `{"scope":"tie","key":"friend","target":"ash","add":1}` | Change the acting resident's outgoing tie to `target`. |
| `say` | `{"scope":"say","key":"bell","set":1,"radius":5}` | Set a memory key for other residents within the radius, using each resident's position at that tick, including those in motion. |

The first three forms take exactly one of `set` and `add`. `say` takes `set` and `radius`, and includes other residents exactly at the radius. If an effect would take a value outside the portable integer range, the rehearsal reports an error.

## Trace JSON

The `run` command accepts 0 to 1,000,000 ticks and emits a JSON object with `ticks`, `events`, `facts`, `ties`, and `residents`. It includes events in resolution order for times from `0` up to but excluding `ticks`. Each event contains `time`, `who`, `rule`, `verb`, `status` (`"ok"` or `"blocked"`), `from`, `to`, `end`, `reason`, `heard`, and `causes`. The `end` tick is exclusive. For a blocked attempt, `to` equals `from` and `end` equals `time + 1`.

`heard` contains unique recipient IDs in ascending ASCII order. Each entry in `causes` is `[time, who, rule]` for an earlier event used in the decision or resolution, including the resident's preceding attempt when present. `facts` and `ties` show the final shared state. Each final resident has `id`, `at` (the destination of its latest successful activity, or its initial place), `free` (next available tick), and `memory`. While a resident is travelling, use its event's `from`, `to`, `time`, and `end` to calculate its position.
