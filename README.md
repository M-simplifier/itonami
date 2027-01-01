# Itonami · いとなみ

**Make a character. Watch a town grow around them.**

[日本語](README.ja.md) · [Website](https://m-simplifier.github.io/itonami/) · [Open Studio](https://m-simplifier.github.io/itonami/studio.html?lang=en) · [Character Studio](https://m-simplifier.github.io/itonami/character.html?lang=en) · [Downloads](https://github.com/M-simplifier/itonami/releases) · [Guides](docs/README.md)

Mara carries a sack of flour across a bridge. Give her fourteen extra ticks to reach the bell. Now Ivo misses the call, another passenger gets the last seat, and a different person brings light to the bakery.

[See both evenings at tick 38](https://m-simplifier.github.io/itonami/studio.html?lang=en&view=compare&t=38&who=ivo). Pick a resident, follow the reasons for a decision, or change one rule and rehearse again.

Itonami is an offline NPC authoring tool and a collection of pure Haskell libraries. Write your own rules for a household, an economy or a crowd. Rehearse a project in a browser or on the command line. Give a tool-using assistant the same project over stdio. Residents need no network, account or language model.

## Start with the town

Open `studio/index.html` from the source tree, or extract the [Windows x64 release](https://github.com/M-simplifier/itonami/releases/latest) and open `index.html`. Open `character.html` alongside it to edit Ivo’s rig, motion and call. The [Studio guide](docs/studio.md) walks through the last seat on the ferry.

With `itonami` on PATH, run the following from the repository or extracted folder. In PowerShell, use `.\itonami.exe` for a local executable.

```sh
itonami check examples/bellwater.json
itonami discover examples/bellwater.json 120 reads --who mara
itonami explain examples/bellwater.json ivo 38
itonami explore examples/bellwater.json 120 ivo answer-bell examples/variants.json
itonami review examples/bellwater.json 120 evening.html examples/delayed.json --who ivo --time 38
```

The variants reveal a boundary. With a 13-tick carry Ivo replies at 28. With 14 ticks, the next decision falls outside his listening window. Send `evening.html` to a collaborator to watch the same moment. It embeds both projects and traces. [CLI and MCP](docs/cli.md) · [Project format](docs/format.md)

## Give the keeper a reason to light the lamp

```haskell
import Data.Function ((&))
import Itonami.Project
import Itonami.Observe

harbour = village 24 [landmark "quay" (0,0), landmark "inn" (3,4)]
  [ resident "rower" "quay" & living
      [activity "whistle" 6 & leaving [Say "home" 1 5]]
  , resident "keeper" "inn" & living
      [activity "light" 6 & during (6,10) & whenKnown (listensFor "home")
        & leaving [World "lamp" (Set 1)]] ]

greeting = hears "keeper" "whistle" `before` acts "keeper" "light"
scene = preserve greeting <$> run harbour 12
```

The keeper answers at tick 7. Move the inn a fraction farther away and the whistle goes unheard. [Run this experiment](examples/FirstLight.hs), then try [10,000 workers](examples/City.hs).

| If you want to… | Start here |
|---|---|
| Import a body, direct a gesture and play a voice take on a successful action | [Asset](docs/asset.md) · [Motion](docs/motion.md) · [Voice](docs/voice.md) · [Performance](docs/performance.md) |
| Pass a bowl between hands at different heights and seek to the moment both hold it | [Handwork](docs/handwork.md) · [Potter and apprentice](examples/Handwork.hs) |
| Find out why one animal left the herd early and how the next generation fares | [Ecology](docs/ecology.md) · [Two pastures](examples/Ecology.hs) |
| Follow the same mailbag across midnight as it changes boats | [Relay](docs/relay.md) · [Night mail](examples/Relay.hs) |
| Let a character act on incomplete evidence | [Mind](docs/mind.md) · [Lookout](examples/Lookout.hs) |
| Create ties, keep promises, share seats or trade goods | [Society](docs/society.md) · [Market](examples/Market.hs) |
| Catch a departure or plan a transfer with a group | [Journey](docs/journey.md) · [Last boat](examples/LastBoat.hs) |
| Add NPCs to an existing game clock or change the landscape | [Life](docs/life.md) · [Ametsuchi](docs/ametsuchi.md) |

The JSON project language covers the editable town and its daily rules. Haskell exposes the wider set of game systems. The host game supplies its clock, geometry, persistence, renderer and audio output. Import handles a [documented subset of glTF 2.0](docs/asset.md) and [PCM WAV](docs/voice.md).

## Build

Use GHC 9.6.7 or 9.14.1 and Cabal. The core, tests and CLI use packages bundled with GHC. The Ametsuchi example has its own optional Cabal project.

```sh
cabal build all
cabal test --test-show-details=direct
cabal run itonami -- --help
runghc -XGHC2021 -isrc examples/FirstLight.hs
```

To rebuild the standalone editor and populate the static site, run `runghc -XGHC2021 -iapp -isrc tools/BuildStudio.hs site` before building the CLI. Use `node test/rehearsal.cjs path/to/itonami` to compare the two interpreters. [Windows packaging](docs/windows.md)

## License and feedback

[MIT](LICENSE). The Windows distribution includes [third-party notices and GNU MP source](licenses/README.md). The 0.x API can change. Pin a release for a production game. We welcome questions, bug reports and feature requests through [Issues](https://github.com/M-simplifier/itonami/issues) only. See [feedback policy](CONTRIBUTING.md).
