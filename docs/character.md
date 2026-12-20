# Give Ivo a wave and a voice

Open [Character Studio](../studio/character.html) in a browser. The single HTML file works offline. It builds Ivo, a rigged cat in a baker’s cap, and a short two-note call. Press **Play** to hear the call as the paw goes up. Use the language button for English or Japanese.

## Try a different greeting

1. Drag across the waveform to stop near **0.60 s**. Click the raised paw, or choose **Waving paw** under **Pose**. If the sleeve gets in the way, use **Show joints** above the stage.
2. Turn **Z** to **−25°**. Play again to see how the change follows the wave. **Reset joint** clears just that part. **Reset pose** clears every joint edit and the whole-body rotation.
3. Stop at **0.92 s** and choose **Start here**. Return to the beginning and play. Ivo now holds the paw up a moment before calling. The small play button next to the WAV auditions the voice alone. Gain **1** plays the source at its original level.
4. Try **Watch the ferry** in the motion list. The same edits carry over to the second clip. Choose **Rest pose** to work from the model’s bind transforms.

Drag the picture or use the arrow keys with the stage focused to turn the camera. These changes stay in the viewer. To turn Ivo in the saved performance, choose **Whole body** and adjust **Y**. Set **Tint** to white to recover the original colours.

The playhead measures seconds from the start of the action. The first play starts at zero even though the opening still catches Ivo mid-wave. Scrubbing chooses a new starting point. The preview holds the final pose if the voice runs longer than the motion. Repeat restarts the whole take, including the voice.

## Save the performance

**Resident ID** and **Rule ID** identify a successful action. The sample uses `ivo` and `answer-bell` from [Bellwater](../examples/bellwater.json). Keep those IDs when you change the wording of the activity. A game can play the same performance when that rule succeeds again.

Choose **Save recipe** to download `ivo-answer-bell.json`. The JSON contains edits and filenames. Use the download arrows beside **GLB** and **WAV** to keep `ivo.glb` and `ivo.wav` with the recipe. If your browser adds a suffix to a repeated download, restore the exact filenames listed in the JSON. Save before reloading the page.

To reopen a take, use **Open files** or drop the JSON, GLB and WAV together. You can also open the assets individually and then load the JSON. A matching asset already open in the studio can be reused. Matching uses the exact filename, so supply the original files when different versions share a name. Re-exporting a model can change its node and animation indices.

Check the downloaded files from their directory with the installed CLI.

```console
itonami performance ivo-answer-bell.json ivo.glb 0.60 ivo.wav
```

With the original timing, the voice is 0.05 seconds into the call. With the later start above, it is still waiting. The [Haskell playback guide](performance.md) explains the JSON fields, event timing and scene geometry. The game chooses seconds per tick and how long the action lasts. Check that the gesture fits before the action ends.

## Bring your own model or sound

**Open GLB** replaces the mesh, clip, tint and pose. It keeps the current IDs and voice. **Open WAV** starts a new sound at zero seconds and gain 1. Use the × next to the WAV for a silent performance. For another complete example, open [the lantern](../examples/figure/lantern.glb), [its voice](../examples/voice/ferry-answer.wav) and [its recipe](../examples/figure/lantern.json). Choose **Hinge** and change **Z** to see the lantern swing from a different angle.

| Input | Preparing it for the studio |
| --- | --- |
| GLB 2.0 | Embed one binary buffer. Use triangles, material colours or vertex colours. Bake textures into vertex colours. Supply translation, rotation and static scale as separate node properties. |
| Skin and clips | Use up to four joint weights per vertex. Key translation and rotation with LINEAR or STEP interpolation. The viewer accepts static meshes too. It has no morph targets, animated scale, sparse accessors or mesh compression. |
| WAV | Use mono or stereo integer PCM at 8–96 kHz, with 8, 16, 24 or 32 bits per sample. The limit is 16 million samples across channels. |
| Recipe | Use version 1 JSON, up to 1 MiB. Keep the original filenames without directories. |

The browser limits each asset to 32 MiB. It previews up to 2,048 nodes, 150,000 vertices, 150,000 triangles and 300,000 animation keys, with additional limits on buffer expansion and overlapping faces. Smaller assets scrub more smoothly. The stage uses flat lighting and opaque colours. Your game controls shading, transparency and audio output. The workbench reads only local files you select and never resolves external asset URLs.
