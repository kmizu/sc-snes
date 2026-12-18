# sc-snes

**AIコーディングエージェントの実力を試すために作った実験プロジェクトです。** ハードウェアの仕様を読み、Scala 3 でエミュレーションを一から実装し、テストで不具合を追ってどこまで互換性を高められるかを検証しています。市販ゲームのデータや BIOS は配布していません。自作ソフトや、利用する権利のあるデータで試してください。

[Windows x64 版をダウンロード](https://github.com/kmizu/sc-snes/releases/latest) · [互換性と検証範囲](COMPATIBILITY.md)

![SC-SNES の起動画面。夕暮れの湖と灯台を背景に、ROMを開く、コントローラとキー、前回のROMのボタンが並ぶ](assets/sc-snes-home.png)

起動画面の「コントローラとキー」でキー配列を確認できます。履歴があるときは「前回のROM」から最後に開いたソフトを起動できます。画像では下のデモ「月夜」を使っています。

## 灯台のデモで試す

[![夕暮れの灯台](demo/sunset.png)](demo/sunset.sfc) [![月夜の灯台](demo/night.png)](demo/night.sfc)

[夕暮れ](https://raw.githubusercontent.com/kmizu/sc-snes/main/demo/sunset.sfc) または [月夜](https://raw.githubusercontent.com/kmizu/sc-snes/main/demo/night.sfc) の ROM を保存し、起動した sc-snes にドロップしてください。上の画像は、今回のために作った静止画デモを sc-snes で実行し、10 フレーム目の映像出力をそのまま保存したものです。操作や音声はありません。[生成コードと利用条件](demo/)

## 概要

Scala 3 で CPU・映像・音源を実装した、Windows x64 向けのスーパーファミコンエミュレータ。画面は JavaFX、音声出力は Java Sound、USB コントローラ入力は SDL2 と JNA を使う。標準カートリッジでは外部のエミュレーション用 DLL、BIOS、Java のインストールは不要。一部の特殊チップには別途ファームウェアが必要。ゲーム ROM と特殊チップのファームウェアは同梱していない。

## 起動

1. Windows 10 / 11 x64 で `sc-snes.exe` だけを好きなフォルダに置いてダブルクリックする。インストール、手動での展開、Java の事前準備は不要。
2. 「ROMを開く」かドラッグ＆ドロップで `.sfc`、`.smc`、`.fig`、`.swc`、`.1`、`.st`、`.bs`、`.gb`、`.sgb`、`.zip` を指定する。ZIP 内は最初に見つかった対応ファイルを使う。コマンドラインからは `sc-snes.exe "C:\Games\game.sfc"` でも起動できる。
3. 初回は OS の言語が日本語なら日本語、それ以外は英語。「言語 / Language」からいつでも変更できる。

分割 ROM は `game.1`、`game.2` のように同じフォルダに連番で置き、`.1` を開く。ZIP 内でも同じフォルダの同名の連番を使う。最大 9 分割、結合後 8 MiB まで。各ファイルの 512 バイトのコピーヘッダを取り除き、通常の並び順、Type 1、Game Doctor 24 Mbit（GD24）を自動判定する。元ファイルは変更せず、復元した ROM が同じなら通常版とセーブを共有する。

Type 2 は **ファイル → ROMの並び順を指定して開く → Type 2** で開く。自動判定で画面が崩れる場合も、ここで並べ替えなし、Type 1、GD24 を指定できる。「最近開いたROM」には選んだ並び順も保存される。コマンドラインでは `sc-snes.exe --layout=type2 "game.smc"` のように指定する。指定できる値は `auto`、`plain`、`type1`、`type2`、`gd24`。

起動中は同梱ランタイムなどを `%TEMP%\sc-snes-<ランダムなID>` に一時展開する（約 130 MB）。通常終了時にこの一時フォルダを削除する。EXE の隣にファイルを作る必要はない。セーブデータと設定は別に保持される。

スーファミターボは 256 KiB の BIOS を手元で用意し、`%USERPROFILE%\.sc-snes\firmware\stbios.bin` に置く。1 本なら通常の「ROMを開く」を使う。2 本なら「ファイル」→「スーファミターボを2本開く…」で A、B の順に選ぶか、`sc-snes.exe "A.st" "B.st"` を実行する。先頭 1 MiB が BIOS とそのミラーで、続いて A、オフセット 2 MiB から B が入った結合イメージも読める。セーブはミニカセットごとに分ける。同じ内容の 2 本を使う場合のみ、B のファイル名を `<SHA-256>.p2.srm` にする。

### スーパーゲームボーイ（試験対応）

内蔵ホストでは「表示」→「スーパーゲームボーイの配色」からグレースケール、グリーン、アンバーを選べる。「ゲーム指定」で元の配色に戻る。ゲーム側が `PAL_PRI` で優先権を指定すると、次の色・属性コマンドでゲームの配色に切り替わる。配色の選択はリセットや ROM の再読み込みで解除される。

「入力」→「スーパーゲームボーイで Y も B として使う」をオンにすると、内蔵ホストで Y と B のどちらでも GB の B ボタンを押せる。ゲームが `ICON_EN` で配色やボタン設定の変更を禁止している間は、該当する選択肢が無効になる。PC 側のコントローラとキーの設定はいつでも変更できる。

- 初代ゲームボーイ用の `.gb` または `.sgb` を開く。ZIP にも対応する。画面中央に 160×144 の映像を表示する。通常は 4 階調で、SGB 対応ソフトはゲームが指定した色と背景枠を表示できる。十字キー・A・B・Start・Select は同名ボタンに対応する。セーブは GB 側の ROM の SHA-256 ごとに分ける。
- ROM のみ、MBC1、MBC1M、MBC2、MBC3（時計を含む）、MBC5 に対応する。ゲームボーイカラー専用ソフトや特殊な基板は対象外。
- 2 人対戦では標準パッドを 2 台使う。4 人対応ソフトは「入力」→「ポート 2」→「マルチタップ」を選ぶ。ポート 1 は標準パッドのままにする。ゲームからの人数指定に従い 1〜4P の入力を渡す。
- 内蔵ホストは SGB の楽譜転送、効果音、SNES 側のプログラム転送にも試験対応する。音色は自作の波形による近似。実機のシステムメニューや標準の装飾枠は再現していない。
- 実機の SNES 側 BIOS を使う場合は `%USERPROFILE%\.sc-snes\firmware` に `SGB.sfc` または `SGB2.sfc` を置き、GB 側の ROM を開く。両方ある場合は 2 を優先する。GB 側の 256 バイトの起動 ROM は同じフォルダの `SGB.boot.rom` または `SGB2.boot.rom` から読む。ない場合はヘッダの送信を模擬して $0100 から実行する。市販 BIOS との組み合わせは未検証。

### サテラビュー（試験対応）

- 手元の 1 MiB の BS-X BIOS を `%USERPROFILE%\.sc-snes\firmware\BS-X.bin` に置いてから、メモリーパックの `.bs` または ZIP を開く。BIOS 単体も開ける。BIOS がない場合は、通常のリセットベクタを持ち、フラッシュ上で実行する形式のパックに限り直接起動を試みる。BIOS の初期化に依存するソフトには BIOS が必要。
- 対応ゲームとデータパックを組み合わせる場合は「ファイル」→「ゲームとBSメモリーパックを開く…」で本体、パックの順に選ぶ。コマンドラインでは `sc-snes.exe "base.sfc" "pack.bs"`。パックは 128 KiB、256 KiB、512 KiB、1 MiB、2 MiB、4 MiB に対応する。
- 変更されたパックの内容は `saves\<元パックのSHA-256>.bsflash` に保存する。元のファイルには書き込まない。セクタのロック状態と消去回数は同じパックの `.bsmeta` に保存する。旧形式などでこのファイルがない場合は全セクタ未ロック、消去回数 0 から始める。本体の SRAM は本体 ROM 単位の `.srm` に保存する。BS-X BIOS を使う場合は別のパックでも同じ BIOS の SRAM を共有する。
- ローカルの受信データは `firmware\satellaview\BSX0124-0.bin` のように、チャンネル番号を 4 桁の 16 進数、通番を 0 始まりの 10 進数にして置く。各ファイルは最大 8 MiB、1 パケット分のヘッダ付きデータ。22 バイトずつ受信し、次の通番がなければ 0 に戻る。チャンネル 0 は PC の現地時刻を使う。通常の ROM でも「入力」→「サテラビュー受信機を接続」で受信機を有効にできる。実際の衛星放送は受信しない。
- 受信機の EEPROM は仮の識別番号 `BSA000000000` を返す。書き込み可能な後半 64 バイトは `firmware\satellaview\receiver.eep` に保存し、複数のゲームで共有する。
- サウンドリンクの録音は `firmware\satellaview\soundlink.wav` に置く。推奨形式は 32 kHz、16 ビット PCM、ステレオ。受信機の接続時からゲーム内の時間に合わせて 1 回再生する。起動時は消音され、ゲームが $2197 のビット 7 をクリアすると音が出る。消音中も録音は進み、リセットで先頭に戻る。音声 1・2 は `soundlink.wav`、音声 3・4 は同じフォルダの `soundlink34.wav`。両方の録音が同時に進み、ゲームが $2199 で選局する。録音のない側は無音。放送時刻との自動同期は行わない。

すぐに試せる公開作品に [Space Rescue Squad](https://github.com/undisbeliever/space-rescue-squad/releases/tag/game-jam-v1.1) と [GothicVania](https://github.com/donth77/snes-homebrew/releases/tag/v1.0.0) がある。

## 入力

v0.2.1 から [Windows 版 Snes9x の標準配列](https://github.com/snes9xgit/snes9x/blob/master/win32/docs/readme-windows.txt) に合わせています。一時停止は P です。

| SNES | キーボード（1P） | 標準パッド |
| --- | --- | --- |
| 十字キー | 矢印キー | 十字キーまたは左スティック |
| B / A | C / V | 下 / 右 |
| Y / X | X / D | 左 / 上 |
| L / R | A / S | 左右の肩ボタン |
| Start / Select | Space / Enter | Start / Back |

「入力」→「ポート 1」または「ポート 2」で **NTTデータキーパッド** を選ぶと、標準ボタンに加えて数字 0〜9、K（*）、H（#）、ピリオド、Backspace、End（通信終了）が使える。テンキーでも入力できる。操作表は「入力」メニューに表示される。接続は 1 台まで。ポート 2 を選ぶと標準ボタンのキーボード操作もポート 2 に移る。モデム通信は未対応。

**ターボファイルツイン** は「入力」→「ポート 2」（またはポート 1）で選択する。続いて「入力」→「ターボファイルツイン」で STF（128 KiB）または TFII（8 KiB × 4 バンク）を選び、必要に応じて「書き込み保護」を有効にする。接続は 1 台まで。全ゲームで共有するため、切り替えはアクセスが終わってから行う。保存先は `%USERPROFILE%\.sc-snes\saves\turbo-file-twin.sav`。STF、TFII 1〜4 の順に並ぶ 160 KiB のデータで、初期値は FF。対応ゲームから初期化して使う。初期化は選択中の領域のデータを消すので注意。

標準は USB パッド 2 台。「入力」→「ポート 2」でマルチタップを選ぶと 2〜5P、ポート 1 にも接続すると 1P と 6〜8P を割り当てる。認識順に番号を付ける。1P はキーボードと併用できる。起動後の抜き差しにも対応する。「入力」→「コントローラとキー」で、押しているボタンが緑に変わる。表のセルを選んでパッドのボタンを押すと再割り当てできる。割り当てはデバイス名ごとに保存される。同名機種の設定は共通。汎用 USB パッドで初期配置が合わないときもここで調整できる。

「入力」でマウス、スーパースコープ、Justifier も選べる。ゲーム画面内のマウス操作を選んだ機器に送る。光線銃はポート 2 で使う。左ボタンで発射、右ボタンがカーソルまたはスタート、中ボタンがスコープのポーズ。連射は「入力」で切り替える。光線銃の座標判定は近似。ポインターを使う間は F11 で全画面に切り替える。

「入力」→「ポート 2」→「Justifier（2丁）」では、1丁目はマウス、2丁目はキーボードか2Pパッドで操作する。ピンクの照準が2丁目。矢印キー（十字キー）で移動、C（B）で発射、Space（Start）でスタート。X（Y）を押しながら移動すると微調整できる。V（パッドの A）を押している間は画面外を狙う。このモードではキーボードの操作を2Pに割り当てる。

| 操作 | キー |
| --- | --- |
| ROMを開く | Ctrl+O |
| コントローラとキー | Ctrl+I |
| 一時停止・再開 | P |
| リセット | Ctrl+R |
| ミュート | Ctrl+M |
| 全画面 | F11 または画面をダブルクリック。Esc で戻る |
| 終了 | Ctrl+Q |

ウィンドウからフォーカスが外れると初期設定では一時停止する。「ゲーム」メニューから変更できる。「表示」では 4:3 と正方形ピクセルを切り替えられる。

ゲーム内セーブは SRAM の変更があったときに約 5 秒ごと、ROM の切り替え・終了時に保存する。保存先は `%USERPROFILE%\.sc-snes\saves\<ROMのSHA-256>.srm`。ヘッダの有無やファイル名が違っても、ROM 本体の内容が同じならセーブを共有する。ステートセーブ機能はない。

## 実装と互換性

- `Cpu.scala` は 65C816 の命令、割り込み、ネイティブモードとエミュレーションモードを処理する。`Machine.scala` はバス、WRAM、DMA / HDMA、算術レジスタ、入力、走査線、NTSC / PAL の時間管理を担当する。
- `Cartridge.scala` は LoROM / HiROM / ExLoROM / ExHiROM をヘッダから推定する。最大 8 MiB、分割 ROM、512 バイトのコピーヘッダに対応。並び順は `RomLayout.scala` で復元する。ExLoROM と ExHiROM は実ゲーム未検証。
- `Ppu.scala` は背景モード 0〜7、ウィンドウ、色演算、高解像度表示を処理する。走査線の途中で明るさや表示設定を変えると、その位置で描画を区切る。`PpuObjects.scala` は前の走査線でスプライトを選び、タイルを読み込む。実機のレジスタごとの遅延、インターレース、一部のオフセットや合成処理は近似。
- `Spc.scala` と `Dsp.scala` は SPC700、タイマ、8 音の BRR、ADSR / GAIN、ノイズ、エコーを処理する。既定では自作の 64 バイトの IPL 互換プログラムを使う。起動 ROM を直接参照するソフト向けに、手元の 64 バイトの IPL を `%USERPROFILE%\.sc-snes\firmware\ipl.rom` に置くこともできる。S-DSP は 1 サンプルを 32 クロックに分けて実行し、音声補間には 4 点ガウス補間を使用。補間途中の 16 ビットのあふれと、エコーの 8 タップ FIR の丸めを再現。起動 ROM の内容を直接読むプログラム、厳密なチップ間同期や DSP タイミングに依存するソフトでは動作や音が異なる場合がある。
- `SuperFx.scala` は GSU の命令、分岐遅延、キャッシュ、割り込み、2 / 4 / 8 bpp の描画を実装。メモリやキャッシュの待ち時間は近似。
- `Sa1.scala` はメイン CPU と別に 65C816 を動かす。共有メモリ、割り込み、タイマ、算術演算、ビット読み出し、DMA、キャラクタ変換を実装。バス競合と転送時間の精度には制限がある。
- `Dsp1.scala` は DSP-1 の乗算・三角関数・座標変換・投影などをコマンド単位で実装。固定小数点の演算やテーブルを数式で近似しており、描画位置に差が出る場合がある。距離計算は標準で DSP-1B 相当。実ファームウェアを使わない場合は「ゲーム → DSP-1 / 1A の距離計算」で旧版に切り替えられる。設定は ROM ごとに保存される。
- `Sdd1.scala` は S-DD1 の ROM ページ切り替えと固定アドレス DMA 中のデータ展開を実装。`Obc1.scala` は OBC1 のスプライト用 SRAM と属性ビットの合成を処理する。
- `Hg51b.scala` と `Cx4.scala` は CX4 の 24 ビット CPU、48 ビット積、キャッシュ、DMA、割り込みを実装。ゲーム ROM 内の命令を実行する。内部の演算テーブルは数式から生成する。
- `Spc7110.scala` と `Spc7110Decoder.scala` は SPC7110 のデータ ROM、ページ切替、乗除算、3 モードの展開、行の読み飛ばしと DMA を実装。RTC-4513 搭載基板では `EpsonRtc.scala` がカレンダーと時刻を処理する。保存先はセーブと同じフォルダの `.rtc` ファイル。
- `Srtc.scala` は S-RTC の日時設定と読み取りに対応。ゲームが設定した時刻と PC のローカル時刻との差を、セーブと同じフォルダの `.rtc` ファイルに保存する。
- `Dsp2.scala` は DSP-2 のタイル変換、透過合成、反転、乗算、拡大縮小を実装。拡大縮小は近似。加減算、乗算のハードウェア固有の不具合には未対応。
- 特殊チップはすべて試験対応で、搭載する市販ソフトは未検証。未対応と判定したカートリッジは起動前に警告する。[機能別の検証範囲と残る制限](COMPATIBILITY.md)を参照。

### ST018 のファームウェア

`ArmV3.scala` と `St018.scala` は ARMv3 の 32 ビット命令と本体側の通信ポートを実装している。ST018 用には `%USERPROFILE%\.sc-snes\firmware\st018.rom`（プログラム 128 KiB にデータ 32 KiB を連結、計 160 KiB）または同じフォルダに `st018.program.rom` と `st018.data.rom` が必要。タイミングは近似で、実ファームウェアとゲームの組み合わせは未検証。

### NEC 製 DSP のファームウェア

`NecDsp.scala` の uPD77C25 / uPD96050 コアは、カートリッジのチップ内にあるプログラムを実行する。必要に応じて、手元のファームウェアを `%USERPROFILE%\.sc-snes\firmware\` に置き、ROM を開き直す。EXE の隣に置く必要はない。

| チップ | 単一ファイル | ファームウェアなしの動作 |
| --- | --- | --- |
| DSP-1 / 1A / 1B | `dsp1.rom`、`dsp1a.rom`、`dsp1b.rom` のいずれか | DSP-1 のコマンド実装を使用 |
| DSP-2 | `dsp2.rom` | DSP-2 のコマンド実装を使用 |
| DSP-3 / 4 | `dsp3.rom`、`dsp4.rom` | 必要なファイルを案内 |
| ST010 / 011 | `st010.rom`、`st011.rom` | 必要なファイルを案内 |

標準形式は 24 ビット命令と 16 ビットデータをリトルエンディアンで順に並べた 8 KiB（DSP）または 52 KiB（ST）。同じ名前で `.program.rom` と `.data.rom` に分割した形式も使える。例は `dsp3.program.rom`（6 KiB）と `dsp3.data.rom`（2 KiB）。DSP-1 系が複数ある場合の優先順は 1B → 1 → 1A。ST010 / 011 の 4 KiB の共有 RAM はゲームのセーブとして保存する。

## ビルドと検証

Windows x64、JDK 25、PowerShell 7 を使用。初回は Maven Central から sbt と依存ライブラリを取得する。JDK は JAVA_HOME、次に PATH 上の java.exe から検出する。

```powershell
./build.ps1                         # 単体テストと target/app の作成
./build.ps1 -Run                    # 実行
./build.ps1 -Run -Rom "C:\Games\game.sfc"
./build.ps1 -RomTests               # 公開 ROM を取得し SHA-256 検証後に回帰テスト
./build.ps1 -ChipTests              # Super FX / SA-1 / DSP-1 の公開テストとデモ
./build.ps1 -HardwareTests          # SNES_stuff 15 本、NESER 41 本、描画 47 本、音源 23 本、SGB 105 本、JavaFX の操作
./ci.ps1                            # Windows 用の CI 一式
./build.ps1 -Package                # 単独で起動できる dist/sc-snes.exe
./packaging/Test-Standalone.ps1      # Java のない PATH で起動と終了を確認
./packaging/Test-Standalone.ps1 -Rom "C:\Games\game.sfc"
```

配布するのは **`dist/sc-snes.exe` の 1 ファイルのみ**。JDK 25 の `jpackage --type app-image` で作ったアプリとランタイムを、Windows 標準の .NET Framework 4.x のコンパイラで小さな起動プログラム（`packaging/Standalone.cs`）に埋め込む。WiX は不要。エミュレータ本体は Scala 3 で実装している。

- `assets/` にアプリの ICO と Web 用の favicon.ico、favicon.png、Apple Touch Icon、192・512 px の PNG を収録。`Brand.scala` の共通ピクセル図案から `sbt "Test / runMain scsnes.ExportIcons"` で再生成できる。

sbt が導入済みなら `sbt test` と `sbt run` でも動く。ビルド設定は Scala 3.8.4、OpenJFX 25.0.5。ライブラリと技術資料は [THIRD-PARTY.md](THIRD-PARTY.md) を参照。

| 確認対象 | この環境での結果 |
| --- | --- |
| [gilyon/snes-tests v1.4](https://github.com/gilyon/snes-tests/releases/tag/v1.4) | 65C816 full 1,610 件、basic 1,107 件、SPC700 1,368 件が各 ROM の最終番号で Success。basic は full と重複。クロック精度の試験は含まない |
| GothicVania v1.0.0 | タイトルから Start でプレイ画面に進み、PCM 出力あり |
| Space Rescue Squad Game Jam Demo v1.1 | ZIP から直接起動し、ステージで移動・ジャンプ入力。PCM 出力あり |
| [SPC700 と S-DSP](https://github.com/rmstdope/snes-test-roms/tree/17b401c2695b54f2dff35e0bca6995217181f100) | PeterLemon 7 本で 81 命令コード、blargg 3 本でタイマー、メモリのアクセス時点、S-DSP の再生中の BRR 書き換えや各レジスタのタイミングを検査。2010 年の診断 ROM 12 本でポートからの命令実行、RAM の保護、タイマーの速度と停止を検査。`spc_smp` は元の ROM の IPL 照合までの進行と、IPL 照合を除く 18 項目の合格を別々に検査 |
| [CPU・IRQ・NMI・HDMA](https://github.com/rmstdope/snes-test-roms/tree/17b401c2695b54f2dff35e0bca6995217181f100/KungFuFurby-test-ROMs) | 13 本でスタック転送、割り込みの発生・解除、発生時のバス読み出し、タイマー設定変更、HDMA の初期化・同期・通常 DMA との競合を検査。IRQ と NMI のカウンタ記録を各 4,096 バイト照合 |
| [NESER](https://github.com/rmstdope/snes-test-roms/tree/17b401c2695b54f2dff35e0bca6995217181f100) | 41 本で HDMA による解像度切替、色演算・輝度、Mode 7、スプライト、タイル単位のスクロールを検査。スクロールは起動状態とテスト側で BG3VOFS を 0 に設定した状態を比較 |
| [BS Demo Memory Pack](https://github.com/Krokodyl/bsdemo-mpack/tree/0ff55cce8f0ca0807bad3911b7fbf9d0dc84f9fe) | BIOS を使わずに `.bs` を起動し、コントローラで時刻を表示。2 月 29 日から 3 月 1 日への切り替わりを検査 |
| [Tobu Tobu Girl（Tangram Games）](https://tangramgames.dk/tobutobugirl/) | [公開版](https://github.com/gbdev/database/tree/d345ef2a03a97ede6977c7130e7055e065afa87d/entries/tobutobugirl) を SGB で実行。タイトル、Plains の選択、プレイヤーの移動と上スクロールを 5 画面で照合し、プレイ中の PCM 出力も検査 |
| [undisbeliever](https://github.com/undisbeliever/snes-test-roms) | 47 本で CPU・HDMA による表示切替とスプライトの欠け、VRAM のアドレス変換、Mode 7、文字描画、スクロール、ウィンドウを検査 |
| [Magic Screen](https://github.com/gbdev/database/tree/d345ef2a03a97ede6977c7130e7055e065afa87d/entries/magic-screen)、[DMG vs. Super Game Boy](https://github.com/gbdev/database/tree/d345ef2a03a97ede6977c7130e7055e065afa87d/entries/drludos_dmg-vs-super-game-boy)、[SGB SOU_TRN demo](https://github.com/cloudsmon/sgb_nspc_music) | 専用枠、線を描く操作、配色、効果音、曲の転送・再生・一時停止・切替を検査 |
| [Mooneye](https://github.com/Gekkio/mooneye-test-suite/tree/443f6e1) | GB 側で SGB 向け 67 本とメモリ切替 28 本を実行し、終了位置と合格を表すレジスタ 6 個の値を照合 |
| [blargg の GB 診断](https://github.com/retrio/gb-test-roms/tree/c240dd7d700e5c0b00a7bbba52b53e4ee67b5f15) | SGB で CPU、命令時間、メモリアクセス 2 本、HALT、音源の 6 本を実行し、SNES 側の合格画面全体を照合 |
| [BeagleSatella](https://github.com/hendersa/BeagleSatellaviewTestRom/tree/d3de8564e4c46db83116f7c2926ca61e42b90a77) | コントローラで 2 系統のチャンネル番号を変更し、レジスタと画面に読み戻した値を検査 |
| [SNES_stuff](https://github.com/bbbradsmith/SNES_stuff) | ctrltest_simple の B / A 入力表示、dizworld の Mode 7、twoship の表示、noise31 の PCM を確認 |
| USB 入力 | SDL 仮想パッド 2 台で軸・ハット・ボタン・割り当て変更・切断、8 台でマルチタップ 2 台分のシリアル読み取りを検証。Logicool Cordless RumblePad 2 の実機で SNES の全 12 入力を検出。複数同時押しを含む JOY1 の読出しを確認 |
| [PeterLemon/SNES](https://github.com/PeterLemon/SNES/tree/master/CHIP/GSU) | 31 本で PASS 表示を検出、9 本でピクセル・直線・多角形を検査 |
| [SnesSpeedTest v5.1](https://github.com/VitorVilela7/SnesSpeedTest/releases/tag/v5.1) | SA-1 が動作しベンチマーク結果を表示。実機値との一致は保証しない |
| [OpenSNES v0.56.0](https://github.com/k0b3n4irb/opensnes/releases/tag/v0.56.0) | Super FX 2 本、SA-1 1 本、DSP-1 1 本で描画と画面変化を検査 |
| ロマンシング サ・ガ3（手元の日本語 ROM） | ユリアンで開始、シノンの森での戦闘・移動・メニュー操作、ゲーム内セーブと再起動後のロードを確認。[公開セーブ](https://fantasyanime.com/saga/rs3saves.htm)を別に使用したハリードのテストでは、アビスでビューネイ本体を撃破してマップへ復帰。シノンからアビスまでの連続プレイは未確認。ROM とセーブは配布・自動ダウンロードの対象外 |

GitHub Actions は push、pull request、手動起動で Windows x64 と JDK 25 を使って `ci.ps1` を実行する。すべての公開 ROM は SHA-256 を検査する。市販 ROM は不要。`-HardwareTests` はマウス両ポート、シリアル入力と自動読み取り、色演算や高解像度などの描画、IPL 転送、ノイズ音声を検査する。16 ビット乗除算はそれぞれ 14 × 65,536 通りを公開 ROM 内の参照計算と照合する。JavaFX のメニュー表示、言語変更、一時停止、コントローラ設定を確認し、配布版は Java が PATH にない状態で起動・終了させる。

`-RomTests` は最初の 3 行を自動検査する。ゲームの画面 CRC はこの実装で目視したフレームの回帰検出用。実機との差やエンディングまでの動作は判定しない。個別 ROM は `sbt "Test / runMain scsnes.Probe 90 game.sfc"` で最終画面を target に書き出せる。

## セーブの互換性

他の言語版で保存した名前は、ゲーム内の文字コードが違うと同じバイト列でも別の文字に見える。エミュレータはプレイヤーの命名を維持するため、自動では書き換えない。`src/test/scala/scsnes/RestoreHarid.scala` は検証に用いた公開セーブで「くバ投」と表示されるハリードの名前を、日本語 ROM に格納された既定名に戻す専用ツール。対応する ROM、名前のバイト列、各対象スロットのチェックサムを検査し、新規ファイルだけに書き出す。

```powershell
sbt "Test / runMain scsnes.RestoreHarid Romancing-Sa-Ga3.sfc imported.srm restored.srm"
```

## English quick start

Double-click **sc-snes.exe** on Windows 10/11 x64. No installer, companion files or separate Java installation are needed. The bundled runtime uses about 130 MB of temporary space while running. Choose **言語 → English** if necessary. Drop a ROM or ZIP onto the window. For split images, keep consecutive parts (.1 to .9) together and open .1. Type 1 and Game Doctor 24 Mbit layouts are detected automatically when distinguishable. Choose **File → Open ROM with layout → Type 2** for Type 2 images, or use this menu to override automatic detection. Recent ROMs remembers the selected layout. Press Space to start, Enter for Select, arrows to move, C/V for B/A, X/D for Y/X, and A/S for L/R. P pauses, F11 toggles full screen. Under **Input → Controllers and keys**, click a cell and press the desired controller button. The default is two pads. Input → Port 2 supports a multitap, mouse, Super Scope or Justifier. A second multitap can also use Port 1. In Justifier (two guns) mode, aim the first gun with the mouse. The keyboard controls the pink second sight along with pad 2. Use arrows (D-pad) to aim, C (B) to fire, Space (Start) to start, hold X (Y) for fine movement or V (pad A) to aim off-screen. For one NTT Data Keypad, select it on either port under Input. The keyboard follows that port. Use 0–9, K (*), H (#), period, Backspace and End. See Input → NTT Data Keypad controls for numpad alternatives. Modem communication is unsupported. Select Turbo File Twin on either port and use Input → Turbo File Twin to choose STF or TFII bank 1–4 and write protection. The shared 160 KiB file turbo-file-twin.sav is initially unformatted. Only switch banks when idle. Battery saves are stored in `%USERPROFILE%\.sc-snes\saves`. Super FX, SA-1, DSP-1, DSP-2, S-DD1, OBC1, CX4, SPC7110, RTC-4513 and S-RTC support is experimental. DSP-3, DSP-4, ST010, ST011 and ST018 require user-supplied firmware under `%USERPROFILE%\.sc-snes\firmware` (e.g. `dsp3.rom` or `dsp3.program.rom` plus `dsp3.data.rom`). DSP-1 and DSP-2 use their command implementations unless firmware is provided. For the older distance formula, enable Game → DSP-1 / 1A distance calculation. This setting is saved per ROM and defaults to DSP-1B behavior. Sufami Turbo mini-cartridges need a 256 KiB stbios.bin in the firmware directory or an embedded BIOS. Choose **File → Open Sufami Turbo pair** for a second cartridge. Open a .gb or .sgb file to use the built-in Super Game Boy host. Enhanced games can set colors and borders. For four players, choose Input → Port 2 → Multitap. SGB music and effects use approximate instruments. Optional SGB.sfc or SGB2.sfc firmware is experimental. For offline SoundLink audio place a 32 kHz stereo 16-bit PCM recording in `firmware\satellaview\soundlink.wav`. For channels 3 and 4 use soundlink34.wav alongside it. Both recordings advance from receiver connection even when muted by the game. See COMPATIBILITY.md for test coverage. Timing, graphics and sound are approximate. No games are included.
