"use strict";

const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const os = require("node:os");
const path = require("node:path");
const { parse, validate, run, words, labels } = require("../studio/rehearsal");

const example = name => parse(fs.readFileSync(path.join(__dirname, "../examples", name + ".json"), "utf8"));
const baseline = example("bellwater");
const delayed = example("delayed");
const rule = (project, who, id) => project.residents.find(resident => resident.id === who).rules.find(item => item.id === id);
const event = (trace, who, id) => trace.events.find(item => item.who === who && item.rule === id);
const home = { id: "home", x: 0, y: 0 };
const empty = { version: 1, period: 10, places: [home], residents: [] };

function bellwater() {
  const reverted = structuredClone(delayed);
  assert.equal(rule(reverted, "mara", "carry-flour").duration, 26);
  rule(reverted, "mara", "carry-flour").duration = 12;
  assert.deepEqual(reverted, baseline);

  const changes = [];
  const ordinary = run(baseline, 120, change => changes.push(change));
  const late = run(delayed, 120);
  assert.deepEqual(event(ordinary, "mara", "ring-bell").heard, ["ivo", "niko", "oren"]);
  assert.deepEqual(event(late, "mara", "ring-bell").heard, ["niko", "oren"]);
  assert.equal(event(ordinary, "ivo", "answer-bell").time, 27);
  assert.equal(event(late, "ivo", "answer-bell"), undefined);
  assert.equal(event(ordinary, "niko", "cross-ferry").status, "blocked");
  assert.equal(event(late, "mara", "cross-ferry").reason, "world seats was 0, expected > 0");
  assert.equal(event(late, "mara", "take-bridge").time, 53);
  assert.equal(event(late, "niko", "leave-wick").time, 53);
  assert.deepEqual(changes.filter(change => change.key === "lantern").map(({ time, value }) => [time, value]), [[38, 1], [90, 0]]);
  assert.equal(event(late, "ivo", "light-late").time, 60);
  assert.equal(event(ordinary, "tess", "share-supper").time, 55);
  assert.equal(event(late, "tess", "share-supper").time, 75);
  const twoDays = run(delayed, 240);
  assert.equal(twoDays.residents.find(person => person.id === "mara").memory.deliveries, 2);
  assert.equal(twoDays.ties.find(tie => tie.from === "mara" && tie.to === "ivo").value, 4);
  for (const action of [...ordinary.events, ...late.events]) {
    assert.ok(labels[action.verb]);
    assert.ok(words[action.verb]);
  }

  // Reverse every independent table and each rule list. File order does not
  // decide a race for a resource, a conversation, or the final trace.
  const reordered = structuredClone(baseline);
  reordered.places.reverse();
  reordered.ties.reverse();
  reordered.residents.reverse();
  for (const resident of reordered.residents) resident.rules.reverse();
  assert.deepEqual(run(reordered, 120), ordinary);
}

const walking = {
  ...empty,
  period: 5,
  facts: { constructor: 0 },
  places: [home, { id: "hill", x: 10, y: 0 }, { id: "bridge", x: 5, y: 0 }],
  residents: [
    { id: "runner", at: "home", rules: [
      { id: "walk", at: 0, until: 1, from: "home", to: "hill", duration: 4 },
      { id: "too-soon", at: 2, until: 3, from: "hill", priority: 1 },
      { id: "got-it", at: 4, when: [{ key: "signal", op: "==", value: 1 }] },
      { id: "cross-midnight", at: 4, from: "hill", to: "home", duration: 3 }
    ] },
    { id: "caller", at: "bridge", rules: [{ id: "call", at: 2, until: 3, priority: 1, effects: [
      { scope: "say", key: "signal", set: 1, radius: 0 },
      { scope: "say", key: "alarm", set: 2, radius: 0 },
      { scope: "world", key: "constructor", add: 1 }
    ] }] },
    { id: "witness", at: "bridge", rules: [{ id: "repeat", when: [{ key: "signal", op: ">", value: 0 }] }] },
    { id: "away", at: "hill", rules: [] }
  ],
  ties: [
    { from: "caller", to: "away", kind: "trust", value: 3 },
    { from: "caller", to: "witness", kind: "friend", value: 2 },
    { from: "caller", to: "runner", kind: "friend", value: 1 }
  ]
};

function movingListeners() {
  const changes = [];
  const trace = run(walking, 9, change => changes.push(change));
  assert.deepEqual(event(trace, "caller", "call").heard, ["runner", "witness"]);
  assert.equal(event(trace, "witness", "repeat").time, 3);
  assert.equal(event(trace, "runner", "cross-midnight").end, 7);
  assert.equal(trace.events.some(item => item.who === "runner" && item.time > 4 && item.time < 7), false);
  assert.equal(trace.events.some(item => item.rule === "too-soon" && item.time < 5), false);
  assert.equal(trace.facts.constructor, 2);
  assert.equal(trace.residents.find(person => person.id === "away").memory.signal, undefined);
  assert.deepEqual(changes.filter(change => change.scope === "say").map(({ key, target }) => [key, target]), [
    ["signal", "runner"], ["signal", "witness"], ["alarm", "runner"], ["alarm", "witness"]
  ]);
  assert.deepEqual(trace.ties.map(tie => tie.to), ["runner", "witness", "away"]);
}

function validation() {
  const text = '{"version":1,"period":5,"places":[{"id":"home","name":"扉: [{ 😺 }]","x":-1.5,"y":2}],"residents":[]}';
  assert.equal(parse(text).places[0].name, "扉: [{ 😺 }]");
  assert.throws(() => parse(text.replace('"period":5', '"period":5,"per\\u0069od":4')), /duplicate JSON property/);
  assert.throws(() => parse(text.replace('"x":-1.5', '"x":1e-500')), /outside the finite range/);
  assert.throws(() => parse(text.replace("😺", "\\uD800")), /Unicode string/);
  assert.throws(() => parse(text.replace('"x":-1.5', '"x":0,"x":0')), /duplicate JSON property/);
  assert.throws(() => validate({ ...empty, script: "ignored" }), /unknown field/);
  assert.throws(() => validate({ ...empty, places: [{ ...home, id: "home\n" }] }), /identifier/);
  assert.throws(() => validate({ ...empty, residents: [{ id: "r", at: "missing" }] }), /missing identifier/);
  assert.throws(() => validate({ ...empty, residents: [{ id: "r", at: "home", rules: [{ id: "bad", from: null }] }] }), /identifier/);
  assert.throws(() => validate({ ...empty, residents: [{ id: "r", at: "home", rules: [{ id: "r", at: 1, until: 1 }] }] }), /until/);
  assert.throws(() => run(empty, 1_000_001), /Ticks/);
  assert.deepEqual(validate(validate(empty)), validate(empty));

  const overflowing = { ...empty, facts: { total: 1_000_000_000 }, residents: [
    { id: "a", at: "home", rules: [{ id: "too-much", effects: [{ scope: "world", key: "total", add: 1 }] }] }
  ] };
  assert.throws(() => run(overflowing, 1), /outside the score range/);
  assert.equal(overflowing.facts.total, 1_000_000_000);
  assert.throws(() => run({ ...empty, period: 1, residents: [{ id: "a", at: "home", rules: [{ id: "wait" }] }] }, 100_001), /100000 events/);
  assert.equal(run(empty, 1_000_000).events.length, 0);
}

function randomizedProject(n, random) {
  const choose = array => array[random(array.length)];
  const keys = ["candle", "trust", "constructor", "toString"];
  const places = [home, { id: "causeway", x: 5, y: 2 }, { id: "quay", x: 10, y: -2 }];
  const ids = ["wren", "Tern", "otter", "Constructor"].slice(0, 2 + random(3));
  const period = 2 + random(13);
  const op = () => choose(["==", "!=", ">", "<", ">=", "<="]);
  const condition = () => ({ key: choose(keys), op: op(), value: random(5) - 2 });
  const effects = () => {
    const key = choose(keys);
    const value = random(5) - 2;
    const scope = choose(["world", "self", "say", "tie"]);
    if (scope === "say") return { scope, key, set: value, radius: choose([0, 2, 5, 10, 50]) };
    const update = random(2) ? { add: value } : { set: value };
    if (scope === "tie") return { scope, key, ...update, target: choose(ids) };
    return { scope, key, ...update };
  };
  const createRule = (_, index) => {
    const at = random(period);
    const until = at + 1 + random(period - at);
    const from = random(2) ? { from: choose(places).id } : {};
    const to = random(2) ? { to: choose(places).id } : {};
    const local = condition();
    if (random(2)) local.target = choose(ids);
    return {
      id: "rule-" + index, at, until, ...from, ...to,
      priority: random(5) - 2,
      duration: 1 + random(period + 2),
      when: random(3) ? [] : [local],
      require: random(3) ? [] : [condition(), condition()],
      effects: Array.from({ length: random(5) }, effects)
    };
  };
  return {
    version: 1,
    title: "Rehearsal 風 " + n,
    period,
    facts: { constructor: random(3), candle: random(3) },
    places,
    residents: ids.map(id => ({
      id, at: choose(places).id, memory: { trust: random(2) },
      rules: Array.from({ length: 1 + random(9) }, createRule)
    })),
    ties: ids.map(id => ({ from: id, to: choose(ids), kind: "trust", value: random(3) }))
  };
}

function parity(executable) {
  const temp = fs.mkdtempSync(path.join(os.tmpdir(), "itonami-rehearsal-"));
  const file = path.join(temp, "project.json");
  let seed = 0x4ac317ed;
  function random(range) {
    seed ^= seed << 13;
    seed ^= seed >>> 17;
    seed ^= seed << 5;
    return (seed >>> 0) % range;
  }
  function check(project, ticks) {
    fs.writeFileSync(file, JSON.stringify(project), "utf8");
    const result = JSON.parse(execFileSync(executable, ["run", file, String(ticks)], { encoding: "utf8" }));
    assert.deepEqual(run(project, ticks), result, project.title + " at tick " + ticks);
  }
  try {
    for (const project of [baseline, delayed]) {
      for (const ticks of [0, 1, 27, 33, 41, 61, 76, 120, 242, 1_000]) check(project, ticks);
    }
    for (const ticks of [2, 3, 4, 5, 7, 9, 20]) check(walking, ticks);
    for (let n = 0; n < 100; n += 1) {
      const project = randomizedProject(n, random);
      check(project, project.period * (4 + random(6)) + random(project.period));
    }
  } finally {
    if (fs.existsSync(file)) fs.unlinkSync(file);
    fs.rmdirSync(temp);
  }
}

bellwater();
movingListeners();
validation();
if (process.argv[2]) parity(path.resolve(process.argv[2]));
console.log(process.argv[2] ? "Browser rehearsal and 127 Haskell parity checks passed." : "Browser rehearsal checks passed.");
