# Itonami Studio

Open [Studio](../studio/index.html) in a current browser. The page contains the rehearsal, illustrations, editor and sound cues. It works from a local file. Pick **日本語** or **EN** in the top bar to switch languages.

## Who got the last seat?

1. In **Draft**, select Mara and drag the playhead to tick 46. She cannot board the ferry. Open **Why?** and follow Niko’s action at tick 32.
2. Choose **Compare**. Both scenes share a clock. Mara gets the last seat in **A**, and Niko gets it in **B**. Choose either action beneath the scenes to inspect its decision.
3. Select **Draft**, then Mara. Open **Rules** and choose **Carry flour to the bell**. Change **Duration** from 26 to 12, then choose **Apply & rehearse**. Studio runs the draft again from tick zero. In the bundled example that edit makes the two versions agree.
4. Undo the edit and look downstream. Select Ivo and inspect the bakery light at tick 38. The [Bellwater walkthrough](bellwater.md) follows the story through supper.

日本語では「編集案」でマラを選び、時刻 46 の「理由を見る」から、時刻 32 にニコが乗った船へ戻れます。「比較」を開くと、原案で同じ席に座った人がわかります。

## Read the timeline

Click a resident in the scene or choose their portrait. Each colored strip marks an activity. A cross marks a blocked attempt. Click a strip to jump to its decision or drag the playhead above the strips. Large casts share a lane. The **Events** list lets you select individual actions, including simultaneous ones.

- **Residents** shows the selected person’s actions, memories and outgoing relationships. Choose a value to see when it changed. Choose a change to visit the resident who caused it.
- **Places** lists shared facts and landmarks. Pick a place to see who is there and which actions involve it. The map pin toggles labels.
- **Events** filters the run by resident or blocked attempts. **Why?** shows the daily window, priority, relevant values and the resolution order for simultaneous proposals.
- The day and tick control sets the length of both runs. At 1×, playback advances four ticks per second. A zero-length run shows only the starting state. Duration and travel end at the exclusive end tick.
- The speaker starts muted. Turn it on and press play to hear the bell, answer, ferry and window cues. In **Compare** the sound follows B. Scrubbing is silent.

| Key | Action |
| --- | --- |
| Space | Play or pause when focus is outside a control |
| ← or → | Step one tick |
| Shift + ← or → | Jump to the previous or next event time |
| Ctrl or Cmd + Z | Undo a draft edit |
| Ctrl or Cmd + Shift + Z | Redo |
| Ctrl or Cmd + S | Download the draft |
| Escape | Close a sheet or leave the expanded stage |

## Rehearse your own world

Choose **Open** to import a [v1 project](format.md), paste JSON or start a new world. Opening a new original replaces A and B and clears undo history. Choose **Compare with current original** to load a second project into B while keeping A. Use the project title to change the draft’s title, length of day or starting facts. Use **Places** to add a starting point before adding residents to an empty world.

All edits go to B. Choose a resident and **Edit** to change their appearance, starting place, rules, initial memories or relationships. A rule’s memory conditions are read when deciding. Its world conditions are checked again when the resident’s turn comes. Effects run when the action starts. The editor checks the entire draft before applying it. If something fails, the previous rehearsal remains available and the sheet stays open for corrections.

**Compare** groups differences by resident and start tick. It checks action IDs, verbs, outcomes, endpoints, end ticks, listeners and observed value changes. Open the difference count for a list or use the arrows to visit each one. A change to artwork, names or starting values can leave every action unchanged. Compare those fields directly in A and B. The timeline and inspector follow B while both scenes are visible.

## Keep the work

**Export** saves a local copy of the original, the draft, the draft trace or handoff notes for an AI collaborator. The notes include your request, both projects, the selected moment and up to 40 action differences. Review them before sharing. Studio sends nothing. Unsaved edits and the last 50 undo steps live only in this tab.

To make a fresh standalone review with recorded causes, save the edited project as `draft.json` and use a new output filename.

```sh
itonami review examples/bellwater.json 120 review.html draft.json
```

CLI reviews carry Haskell traces. For live edits Studio uses its browser interpreter. In both cases **What led here** links to the preceding attempt and the recorded writers of the values used by the action. A repeated signal still counts even when the value stays the same. To keep interactive work bounded, the browser limits a run to 100,000 events, 100,000 observed changes, one million delivered signals and five million work units. Shorten the rehearsal or run a larger job with the CLI.

Add `--who ivo --time 38` to the review command to open the original paused on Ivo at tick 38. Either option also works on its own. A time alone selects the first decision at that tick or the first resident when there is no decision. A resident alone starts at tick zero.

For a direct link to a scene, append `?lang=en&view=compare&t=32&who=niko` to the page address. Views are `a`, `b` and `compare`. The URL overrides the corresponding saved focus fields. The link selects a moment in the file’s own projects. It cannot carry unsaved edits.
