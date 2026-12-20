(function () {
  "use strict";

  const MAX_SCORE = 1_000_000_000;
  const MAX_TICKS = 1_000_000;
  const MAX_EVENTS = 100_000;
  const MAX_WORK = 5_000_000;
  const MAX_CHANGES = 100_000;
  const byText = (left, right) => left < right ? -1 : left > right ? 1 : 0;
  const byRule = (left, right) => right.priority - left.priority || byText(left.id, right.id);
  const link = (from, to, kind) => [from, kind, to].join("\0");
  const tests = {
    "==": (left, right) => left === right,
    "!=": (left, right) => left !== right,
    ">": (left, right) => left > right,
    "<": (left, right) => left < right,
    ">=": (left, right) => left >= right,
    "<=": (left, right) => left <= right
  };

  function fail(path, reason) {
    throw new Error(path + " " + reason);
  }

  function fields(input, path, allowed) {
    if (input === null || typeof input !== "object" || Array.isArray(input)) {
      fail(path, "must be a JSON object");
    }
    const prototype = Object.getPrototypeOf(input);
    if (prototype !== null && Object.getPrototypeOf(prototype) !== null) {
      fail(path, "must be a plain JSON object");
    }
    if (allowed) {
      for (const key of Object.keys(input)) {
        if (!allowed.includes(key)) fail(path, "has unknown field " + JSON.stringify(key));
      }
    }
    return input;
  }

  function list(input, path, read) {
    if (!Array.isArray(input)) fail(path, "must be an array");
    return Array.from(input, (item, index) => read(item, path + "[" + index + "]"));
  }

  function count(input, path, lower, upper) {
    if (!Number.isInteger(input) || input < lower || input > upper) {
      fail(path, "must be an integer from " + lower + " through " + upper);
    }
    return input === 0 ? 0 : input;
  }

  const score = (value, path) => count(value, path, -MAX_SCORE, MAX_SCORE);

  function coordinate(input, path) {
    if (!Number.isFinite(input) || Math.abs(input) > 1_000_000) {
      fail(path, "must be a finite coordinate from -1000000 through 1000000");
    }
    return input;
  }

  function identifier(input, path) {
    if (typeof input !== "string" || !/^[A-Za-z][A-Za-z0-9_./-]{0,95}$/u.test(input)) {
      fail(path, "must be an identifier (ASCII letter followed by up to 95 letters, digits, or _ . / -)");
    }
    return input;
  }

  function label(input, path) {
    if (typeof input !== "string" || /[\uD800-\uDFFF]/u.test(input)) {
      fail(path, "must be a Unicode string");
    }
    return input;
  }

  function color(input, path) {
    if (typeof input !== "string" || !/^#[A-Fa-f0-9]{6}$/u.test(input)) {
      fail(path, "must be a color in #RRGGBB form");
    }
    return input;
  }

  function readField(input, key, path, read, fallback) {
    if (Object.hasOwn(input, key)) return read(input[key], path + "." + key);
    if (fallback !== undefined) return fallback;
    fail(path + "." + key, "is required");
  }

  function scores(input, path) {
    return Object.fromEntries(Object.entries(fields(input, path)).map(([key, value]) => {
      identifier(key, path + " key");
      return [key, score(value, path + "." + key)];
    }));
  }

  function uniqueIds(items, path, keyOf = item => item.id) {
    const result = new Set();
    for (const item of items) {
      const key = keyOf(item);
      if (result.has(key)) fail(path, "has duplicate identifier " + JSON.stringify(key));
      result.add(key);
    }
    return result;
  }

  function reference(input, path, available) {
    const key = identifier(input, path);
    if (!available.has(key)) fail(path, "refers to missing identifier " + JSON.stringify(key));
    return key;
  }

  function readPlace(input, path) {
    fields(input, path, ["id", "name", "x", "y", "kind"]);
    const id = readField(input, "id", path, identifier);
    return {
      id,
      name: readField(input, "name", path, label, id),
      x: readField(input, "x", path, coordinate),
      y: readField(input, "y", path, coordinate),
      kind: readField(input, "kind", path, identifier, "house")
    };
  }

  function readTest(input, path, residentIds) {
    const allowed = ["key", "op", "value"];
    if (residentIds) allowed.push("target");
    fields(input, path, allowed);
    const key = readField(input, "key", path, identifier);
    const op = readField(input, "op", path, label);
    if (!Object.hasOwn(tests, op)) fail(path + ".op", "must be ==, !=, >, <, >=, or <=");
    const test = { key, op, value: readField(input, "value", path, score) };
    if (Object.hasOwn(input, "target")) {
      test.target = reference(input.target, path + ".target", residentIds);
    }
    return test;
  }

  function readEffect(input, path, residentIds) {
    fields(input, path);
    const scope = readField(input, "scope", path, label);
    const allowed = ["scope", "key", "set"];
    switch (scope) {
      case "say": allowed.push("radius"); break;
      case "tie": allowed.push("target", "add"); break;
      case "self":
      case "world": allowed.push("add"); break;
      default: fail(path + ".scope", "must be world, self, tie, or say");
    }
    fields(input, path, allowed);
    const effect = { scope, key: readField(input, "key", path, identifier) };
    const hasSet = Object.hasOwn(input, "set");
    const hasAdd = Object.hasOwn(input, "add");
    if (hasSet === hasAdd) fail(path, "must contain exactly one of set and add");
    const operation = hasSet ? "set" : "add";
    effect[operation] = score(input[operation], path + "." + operation);
    if (scope === "tie") {
      effect.target = reference(input.target, path + ".target", residentIds);
    }
    if (scope === "say") {
      if (!Number.isFinite(input.radius) || input.radius < 0 || input.radius > 1_000_000) {
        fail(path + ".radius", "must be finite and between 0 and 1000000");
      }
      effect.radius = input.radius;
    }
    return effect;
  }

  function readRule(input, path, period, placeIds, residentIds) {
    fields(input, path, ["id", "verb", "priority", "at", "until", "from", "to", "duration", "when", "require", "effects"]);
    const id = readField(input, "id", path, identifier);
    const at = readField(input, "at", path, (value, field) => count(value, field, 0, period - 1), 0);
    const until = readField(input, "until", path, (value, field) => count(value, field, at + 1, period), period);
    const rule = {
      id,
      verb: readField(input, "verb", path, identifier, id),
      priority: readField(input, "priority", path, score, 0),
      at,
      until,
      duration: readField(input, "duration", path, (value, field) => count(value, field, 1, MAX_SCORE), 1),
      when: readField(input, "when", path, (value, field) => list(value, field, (item, here) => readTest(item, here, residentIds)), []),
      require: readField(input, "require", path, (value, field) => list(value, field, readTest), []),
      effects: readField(input, "effects", path, (value, field) => list(value, field, (item, here) => readEffect(item, here, residentIds)), [])
    };
    for (const key of ["from", "to"]) {
      if (Object.hasOwn(input, key)) rule[key] = reference(input[key], path + "." + key, placeIds);
    }
    return rule;
  }

  // The normalized copy retains just the v1 fields, including explicit zeros.
  function validate(input) {
    const path = "Project";
    fields(input, path, ["version", "title", "period", "facts", "places", "residents", "ties"]);
    if (!Object.hasOwn(input, "version") || input.version !== 1) fail(path + ".version", "must be 1");
    const period = readField(input, "period", path, (value, here) => count(value, here, 1, MAX_TICKS));
    const places = list(input.places, path + ".places", readPlace);
    const placeIds = uniqueIds(places, path + ".places");
    const residentsPath = path + ".residents";
    if (!Array.isArray(input.residents)) fail(residentsPath, "must be an array");
    count(input.residents.length, residentsPath + " length", 0, 10_000);
    const residentIds = uniqueIds(list(input.residents, residentsPath, (resident, here) => ({
      id: readField(fields(resident, here, ["id", "name", "at", "look", "color", "memory", "rules"]), "id", here, identifier)
    })), residentsPath);
    let ruleCount = 0;
    const residents = list(input.residents, residentsPath, (resident, here) => {
      const id = resident.id;
      const rules = readField(resident, "rules", here, (value, field) => {
        if (!Array.isArray(value)) fail(field, "must be an array");
        ruleCount += value.length;
        count(ruleCount, "Project rule count", 0, 200_000);
        return list(value, field, (item, rulePath) => readRule(item, rulePath, period, placeIds, residentIds));
      }, []);
      uniqueIds(rules, here + ".rules");
      return {
        id,
        name: readField(resident, "name", here, label, id),
        at: readField(resident, "at", here, (value, field) => reference(value, field, placeIds)),
        look: readField(resident, "look", here, identifier, "cat"),
        color: readField(resident, "color", here, color, "#C86143"),
        memory: readField(resident, "memory", here, scores, {}),
        rules
      };
    });
    const ties = readField(input, "ties", path, (value, here) => list(value, here, (tie, tiePath) => {
      fields(tie, tiePath, ["from", "to", "kind", "value"]);
      return {
        from: reference(tie.from, tiePath + ".from", residentIds),
        to: reference(tie.to, tiePath + ".to", residentIds),
        kind: readField(tie, "kind", tiePath, identifier),
        value: readField(tie, "value", tiePath, score)
      };
    }), []);
    uniqueIds(ties, path + ".ties", tie => link(tie.from, tie.to, tie.kind));
    return {
      version: 1,
      title: readField(input, "title", path, label, ""),
      period,
      facts: readField(input, "facts", path, scores, {}),
      places,
      ties,
      residents
    };
  }

  // Check the token stream for conditions native JSON.parse loses, including
  // duplicate names after unescaping and numbers rounded to zero by the parser.
  function parse(source) {
    if (typeof source !== "string") fail("Project source", "must be a string");
    const input = JSON.parse(source);
    const containers = [];
    const tokens = /"(?:[^"\\]|\\[\s\S])*"|[{}\[\]:]|-?[0-9]+(?:\.[0-9]+)?(?:[Ee][+-]?[0-9]+)?/g;
    let previous = "";
    for (const match of source.matchAll(tokens)) {
      const token = match[0];
      switch (token) {
        case "{":
        case "[":
          if (containers.length >= 128) fail("Project source", "has more than 128 nested JSON containers");
          containers.push(token === "{" ? new Set() : null);
          break;
        case "}":
        case "]":
          containers.pop();
          break;
        case ":": {
          const names = containers[containers.length - 1];
          const name = JSON.parse(previous);
          if (names.has(name)) fail("Project source", "has duplicate JSON property " + JSON.stringify(name));
          names.add(name);
          break;
        }
        default:
          if (token[0] !== '"') {
            if (token.length > 1024) fail("Project source", "has a number longer than 1024 characters");
            const number = Number(token);
            if (!Number.isFinite(number) || (number === 0 && /[1-9]/.test(token.split(/[Ee]/, 1)[0]))) {
              fail("Project source", "has a number outside the finite range");
            }
          }
      }
      previous = token;
    }
    validate(input);
    return input;
  }

  function positionAt(state, time) {
    const { place, origin, departure, free } = state;
    if (!origin || time >= free) return place;
    const part = (time - departure) / (free - departure);
    return {
      x: origin.x + (place.x - origin.x) * part,
      y: origin.y + (place.y - origin.y) * part
    };
  }

  function run(project, ticks, onChange) {
    const input = validate(project);
    count(ticks, "Ticks", 0, MAX_TICKS);
    if (onChange !== undefined && typeof onChange !== "function") fail("Change observer", "must be a function");
    const { period } = input;
    const places = new Map(input.places.map(place => [place.id, place]));
    const facts = new Map(Object.entries(input.facts));
    const ties = new Map(input.ties.map(tie => [link(tie.from, tie.to, tie.kind), tie.value]));
    const states = input.residents
      .sort((left, right) => byText(left.id, right.id))
      .map(({ id, at, memory, rules }) => ({
        id, place: places.get(at), origin: null, departure: 0, free: 0,
        memory: new Map(Object.entries(memory)), rules: rules.sort(byRule), attempted: new Map()
      }));
    const events = [];
    // A write is evidence even when it repeats an existing value. Keep this
    // distinct from the value-change history used by the timeline.
    const writers = new WeakMap();
    let ticket;
    let work = 0;
    let changes = 0;
    let deliveries = 0;

    function spend(units) {
      work += units;
      if (work > MAX_WORK) fail("Rehearsal", "exceeds the browser work limit. Shorten the run or simplify the project");
    }

    function write(table, slot, who, rule, effect, target, time) {
      const prior = table.get(slot);
      const before = prior ?? 0;
      const value = effect.set ?? (before + effect.add);
      if (Math.abs(value) > MAX_SCORE) {
        fail("Tick " + time + ", " + who + "/" + rule, "would put " + effect.key + " outside the score range");
      }
      table.set(slot, value);
      if (!writers.has(table)) writers.set(table, new Map());
      writers.get(table).set(slot, ticket);
      if (onChange && prior !== value) {
        changes += 1;
        if (changes > MAX_CHANGES) fail("Rehearsal", "has more than 100000 observed changes");
        onChange({ time, who, rule, scope: effect.scope, key: effect.key, target, before, value });
      }
    }

    for (let time = 0; time < ticks;) {
      const phase = time % period;
      const dayStart = time - phase;
      let nextWake = ticks;
      const proposals = [];
      spend(states.length);

      // All proposals see the same memory and ties. If a tick is empty, none
      // of that state can change before the earliest free time or rule window.
      for (const state of states) {
        if (state.rules.length === 0) continue;
        if (time < state.free) {
          nextWake = Math.min(nextWake, state.free);
          continue;
        }
        for (const rule of state.rules) {
          spend(1 + rule.when.length);
          if (rule.from !== undefined && rule.from !== state.place.id) continue;
          const matches = rule.when.every(({ key, op, value, target }) => {
            const actual = target === undefined ? state.memory.get(key) : ties.get(link(state.id, target, key));
            return tests[op](actual ?? 0, value);
          });
          if (!matches) continue;
          if (state.attempted.get(rule.id) === dayStart || phase >= rule.until) {
            nextWake = Math.min(nextWake, dayStart + period + rule.at);
          } else if (phase < rule.at) {
            nextWake = Math.min(nextWake, dayStart + rule.at);
          } else {
            const evidence = new Set();
            if (state.previous) evidence.add(state.previous);
            for (const { key, target } of rule.when) {
              const ref = target === undefined ? writers.get(state.memory)?.get(key)
                : writers.get(ties)?.get(link(state.id, target, key));
              if (ref) evidence.add(ref);
            }
            proposals.push({ state, rule, evidence });
            break;
          }
        }
      }

      if (proposals.length === 0) {
        time = nextWake;
        continue;
      }
      proposals.sort((left, right) => right.rule.priority - left.rule.priority || byText(left.state.id, right.state.id));
      for (const { state, rule, evidence } of proposals) {
        if (events.length >= MAX_EVENTS) fail("Rehearsal", "has more than 100000 events");
        state.attempted.set(rule.id, dayStart);
        const from = state.place.id;
        const heard = new Set();
        const event = {
          time, who: state.id, rule: rule.id, verb: rule.verb, status: "ok",
          from, to: rule.to ?? from, end: time + rule.duration, reason: "ready", heard: []
        };
        spend(rule.require.length);
        // Facts are read during settlement. A higher-priority proposal may
        // already have spent the last seat on this very tick.
        for (const { key } of rule.require) {
          const ref = writers.get(facts)?.get(key);
          if (ref) evidence.add(ref);
        }
        event.causes = Array.from(evidence).sort((a, b) =>
          a[0] - b[0] || byText(a[1], b[1]) || byText(a[2], b[2]));
        ticket = state.previous = [time, state.id, rule.id];
        const failed = rule.require.find(({ key, op, value }) => !tests[op](facts.get(key) ?? 0, value));
        if (failed) {
          event.status = "blocked";
          event.to = from;
          event.end = time + 1;
          state.origin = null;
          state.free = event.end;
          event.reason = "world " + failed.key + " was " + (facts.get(failed.key) ?? 0) +
            ", expected " + failed.op + " " + failed.value;
        } else {
          const point = state.place;
          state.origin = point;
          state.place = places.get(event.to);
          state.departure = time;
          state.free = event.end;
          spend(rule.effects.length);
          for (const effect of rule.effects) {
            const { key, target } = effect;
            switch (effect.scope) {
              case "world":
                write(facts, key, state.id, rule.id, effect, null, time);
                break;
              case "self":
                write(state.memory, key, state.id, rule.id, effect, state.id, time);
                break;
              case "tie":
                write(ties, link(state.id, target, key), state.id, rule.id, effect, target, time);
                break;
              case "say":
                spend(states.length);
                for (const listener of states) {
                  if (state === listener) continue;
                  const { x, y } = positionAt(listener, time);
                  const dx = x - point.x;
                  const dy = y - point.y;
                  if (dx * dx + dy * dy <= effect.radius * effect.radius) {
                    deliveries += 1;
                    if (deliveries > 1_000_000) fail("Rehearsal", "has more than one million delivered signals");
                    write(listener.memory, key, state.id, rule.id, effect, listener.id, time);
                    heard.add(listener.id);
                  }
                }
                break;
            }
          }
        }
        event.heard = Array.from(heard).sort(byText);
        events.push(event);
      }
      time += 1;
    }

    return {
      ticks: ticks === 0 ? 0 : ticks,
      events,
      facts: Object.fromEntries(facts),
      ties: Array.from(ties).sort(([left], [right]) => byText(left, right)).map(([slot, value]) => {
        const [from, kind, to] = slot.split("\0");
        return { from, to, kind, value };
      }),
      residents: states.map(({ id, place, free, memory }) => ({
        id, at: place.id, free, memory: Object.fromEntries(memory)
      }))
    };
  }

  const labels = Object.freeze({
    "pack-flour": "Tie the flour sack",
    "carry-flour": "Carry flour to the bell",
    "ring-bell": "Ring across the water",
    "walk-to-quay": "Walk down to the quay",
    "cross-ferry": "Take the ferry",
    "back-to-bell": "Go back up the steps",
    "take-bridge": "Take the stone bridge",
    "leave-bridge": "Follow the lane to the bakery",
    "from-landing": "Follow the bank to the bakery",
    "deliver-flour": "Deliver the flour",
    "home-by-bridge": "Start home over the bridge",
    "home-by-bell": "Pass the quiet bell",
    "back-to-mill": "Walk home to the mill",
    "listen-at-landing": "Go listen at the landing",
    "answer-bell": "Call back across the water",
    "go-back-alone": "Go back to a dark bakery",
    "bring-the-greeting": "Go back to light the window",
    "light-window": "Light the bakery window",
    "light-late": "Light the window with the spare wick",
    "close-bakery": "Put out the window light",
    "watch-window": "Look for the bakery light",
    "bring-supper": "Bring the supper tin",
    "watch-again": "Look across the lane again",
    "bring-late-supper": "Bring the supper tin",
    "share-supper": "Share supper by the window",
    "carry-tin-home": "Carry the empty tin home",
    "ready-ferry": "Unfasten the ferry rope",
    "row-to-landing": "Row to the east landing",
    "row-to-quay": "Row back to the mill quay",
    "moor-ferry": "Moor the ferry for the night",
    "carry-wick": "Bring a spare wick to the quay",
    "walk-wick-home": "Take the wick back to market",
    "bring-wick-east": "Bring the wick to the bakery",
    "leave-wick": "Leave a spare wick",
    "start-wick-home": "Go down to the landing",
    "ride-to-quay": "Ride back to the mill quay",
    "back-to-market": "Go home past the stalls",
  });

  const translations = {
    "Bellwater": "鐘の渡し",
    "Watermill": "水車小屋",
    "Bell Post": "鐘楼",
    "Mill Quay": "水車岸",
    "East Landing": "東の船着場",
    "Window Bakery": "窓辺のパン屋",
    "Tess's House": "テスの家",
    "Wick Market": "灯芯の市",
    "Stone Bridge": "石橋",
    "Mara": "マラ",
    "Ivo": "イーヴォ",
    "Tess": "テス",
    "Oren": "オレン",
    "Niko": "ニコ",
    "Tie the flour sack": "粉袋の口を結ぶ",
    "Carry flour to the bell": "粉を担いで鐘楼へ向かう",
    "Ring across the water": "対岸へ鐘を鳴らす",
    "Walk down to the quay": "船着場へ下りる",
    "Take the ferry": "渡し舟に乗る",
    "Go back up the steps": "石段を上り直す",
    "Take the stone bridge": "石橋に向かう",
    "Follow the lane to the bakery": "小道をたどってパン屋へ",
    "Follow the bank to the bakery": "川沿いを歩いてパン屋へ",
    "Deliver the flour": "粉を届ける",
    "Start home over the bridge": "橋を渡って帰路につく",
    "Pass the quiet bell": "静かな鐘楼を通る",
    "Walk home to the mill": "水車小屋に帰る",
    "Go listen at the landing": "船着場に鐘を聞きに行く",
    "Call back across the water": "対岸へ呼び返す",
    "Go back to a dark bakery": "灯りの消えたパン屋に帰る",
    "Go back to light the window": "窓に灯りをともすために戻る",
    "Light the bakery window": "パン屋の窓に灯りをともす",
    "Light the window with the spare wick": "予備の灯芯で窓を照らす",
    "Put out the window light": "窓の灯りを消す",
    "Look for the bakery light": "パン屋の窓を見やる",
    "Bring the supper tin": "夕食の缶を持って行く",
    "Look across the lane again": "もう一度、通りの向こうをのぞく",
    "Share supper by the window": "窓辺で夕食を分け合う",
    "Carry the empty tin home": "空の缶を持って帰る",
    "Unfasten the ferry rope": "渡し舟のもやいを解く",
    "Row to the east landing": "東の船着場へこぐ",
    "Row back to the mill quay": "水車岸へ舟をこぎ戻す",
    "Moor the ferry for the night": "渡し舟をつないで夜を迎える",
    "Bring a spare wick to the quay": "予備の灯芯を船着場に運ぶ",
    "Take the wick back to market": "灯芯を持って市に戻る",
    "Bring the wick to the bakery": "パン屋に灯芯を運ぶ",
    "Leave a spare wick": "予備の灯芯を置いていく",
    "Go down to the landing": "東の船着場へ下りる",
    "Ride back to the mill quay": "渡し舟で水車岸へ戻る",
    "Go home past the stalls": "店先を通って帰る",
    "friend": "親しさ",
    "seats": "空席",
    "lantern": "窓の灯り",
    "flour": "粉",
    "wick": "灯芯",
    "bell": "鐘の音",
    "answer": "返事",
    "saw_lamp": "窓の灯りを見た",
    "deliveries": "粉を届けた回数",
    "shared_suppers": "夕食を分け合った回数"
  };
  const words = Object.freeze({
    ...translations,
    ...Object.fromEntries(Object.entries(labels).map(([id, name]) => [id, translations[name]]))
  });

  const api = Object.freeze({ parse, validate, run, words, labels });
  if (typeof module === "object" && module.exports) module.exports = api;
  if (typeof window === "object") window.Itonami = api;
}());
