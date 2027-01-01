# いとなみ · Itonami

**一人を創る。人生を編む。世界に、暮らしが宿る。**

[English](README.md) · [公式ページ](https://m-simplifier.github.io/itonami/?lang=ja) · [町を開く](https://m-simplifier.github.io/itonami/studio.html?lang=ja) · [人物工房](https://m-simplifier.github.io/itonami/character.html?lang=ja) · [配布版](https://github.com/M-simplifier/itonami/releases/latest)

水車小屋のマラが、粉袋を抱えて鐘楼まで歩く。ここにかかる時間を、少しだけ長くしてみてください。

鐘が鳴るころには、対岸のイヴォはもう帰ったあと。渡し舟の最後の一席には別の人が座る。そして、パン屋に明かりがともるのは、思いがけない人のおかげです。

[同じ夜の、ふたつの窓を見比べる](https://m-simplifier.github.io/itonami/studio.html?lang=ja&view=compare&t=38&who=ivo)

いとなみは、ゲームに暮らす住民を作り、行動の理由を調べ、作品に組み込むためのツールと純粋 Haskell ライブラリです。住民の判断はすべて手元で計算できます。アカウントも言語モデルも要りません。

## まず一晩、町を動かす

[Windows x64 版](https://github.com/M-simplifier/itonami/releases/latest)を展開し、`index.html` を開きます。ソースからなら `studio/index.html` です。どちらもオフラインで動きます。

1. 「編集案」でマラを選び、時刻を 46 に合わせます。「理由を見る」から、最後の一席が埋まった時刻へ戻れます。
2. 「比較」で、渡し舟に誰が座っているか見比べます。続いて、対岸にあるパン屋の窓を見てください。
3. 編集案で袋を運ぶ行動の長さを 26 から 12 に戻し、町をもう一度動かします。今度はイヴォの返事が聞けるでしょうか。

「書き出す」から町の JSON や、選んだ時刻と変更点を含む相談用の資料を保存できます。資料を誰かに渡す操作は、ご自身で行ってください。

## 一人の芝居を仕上げる

`character.html` を開き、イヴォの前足を選んで角度を変え、声を出すタイミングを合わせます。手持ちのモデルや動きを含む GLB、声の WAV にも差し替えられます。[対応する形式](docs/asset.md)と[音声の条件](docs/voice.md)をご覧ください。

住民 ID と行動 ID を指定して演技の設定を保存します。ゲーム側は、[行動が成立した瞬間からの経過秒](docs/performance.md)で、姿勢、変形したモデル、声の再生位置、口の開きを取り出せます。町の画面では住民を絵で表示します。3D の演技は人物工房とゲーム側で確認できます。

## AI と一緒に場面を探す

配布版のフォルダーで PowerShell を開きます。

```powershell
.\itonami.exe roster examples/bellwater.json
.\itonami.exe discover examples/bellwater.json 120 reads --who mara
.\itonami.exe explain examples/bellwater.json ivo 38
.\itonami.exe explore examples/bellwater.json 120 ivo answer-bell examples/variants.json
.\itonami.exe review examples/bellwater.json 120 evening.html examples/delayed.json --who ivo --time 38
```

袋を運ぶ時間が 13 なら、イヴォは時刻 28 に返事をします。14 だと、鐘を聞いた次の瞬間には返事の機会が終わっています。`evening.html` を開くと、イヴォを選んだ時刻 38 から二つの案を確かめられます。[CLI と MCP](docs/cli.md)

## 作品ごとの暮らしを組み立てる

JSON で扱うのは場所、住民、日課、記憶、関係、町で共有する値です。さらに Haskell では、その作品だけの行動や関係を型で定義し、必要な仕組みを選んで使えます。

- [笛に気づいた宿屋の主人が、明かりをつける](examples/FirstLight.hs)
- [陶工が器を下げ、弟子の手が届くのを待ってから離す](examples/Handwork.hs) · [手渡しの仕組み（英語）](docs/handwork.md)
- [親が一頭だけ群れを離れ、子のもとへ帰る。草を刈ったらどうなる？](examples/Ecology.hs) · [群れと世代交代の仕組み（英語）](docs/ecology.md)
- [夜の郵便船で、日付が変わり船を乗り換えても同じ郵袋を追う](examples/Relay.hs) · [定期便の荷物を追う仕組み（英語）](docs/relay.md)
- [限られた手掛かりから、次の行動を選ぶ](examples/Lookout.hs)
- [市場で売買する、約束を守る](examples/Market.hs)
- [一緒に帰りたい人たちが、最終便に乗る](examples/LastBoat.hs)
- [住民一万人の一日を、途中で時間を区切って確かめる](examples/City.hs)
- [あめつちと組み合わせ、風の強い日に踏み跡が延びる様子を確かめる](docs/ametsuchi.md)

[導入とビルド](README.md#build) · [ガイド一覧](docs/README.md) · [JSON 仕様](docs/format.md)

## ライセンスとご連絡

[MIT](LICENSE) で公開しています。Windows 版の同梱物には[個別のライセンス](licenses/README.md)があります。0.x では API が変わることがあります。作品で利用する際はバージョンを固定してください。ご質問や不具合、要望は [Issues](https://github.com/M-simplifier/itonami/issues) でお知らせください。[受付方針](CONTRIBUTING.md)
