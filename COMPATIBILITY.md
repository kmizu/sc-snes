# SNES の互換性と検証範囲

全機能の再現には達していない。以下は実装した機能と、現在の自動テストで検出できる不具合を対応付けたもの。検証には [Fullsnes](https://problemkaputt.de/fullsnes.htm) のレジスタとタイミングの記述、公開テスト ROM、合成した入力を使用している。

| 対象 | CI で確認する動作 | 残る制限 |
| --- | --- | --- |
| 65C816 | [単命令検査](src/test/scala/scsnes/CpuChecks.scala) 256 命令・両モード、WDM のバス時間、gilyon の full と basic が最終番号で Success。モード切替、リセット、実行幅を単体検査。Super FX の IRQ 解除読み出しと SA-1 の IRQ 許可・解除書き込みの直前の割り込み判定と復帰番地。通常 DMA 復帰直後の IRQ / NMI と HDMA 中に発生したタイマー IRQ の復帰番地。IRQ / NMI の診断 9 本で最終分岐と画面の色を照合。TSC のスタック転送とフラグ、[スタック命令と NMI・RTI のバス順序](src/test/scala/scsnes/StackCyclesSuite.scala) を検査 | 一部の命令内のバスサイクル、DMA や停止中の割り込み受付、リセット時の未初期化 RAM とスタックの状態 |
| バス、DMA、HDMA | VRAM 転送、A バスと WRAM のアクセス制限、乗算 8 サイクルと除算 16 サイクルの途中経過、[Multest](https://github.com/bbbradsmith/SNES_stuff/tree/3143bc8cf2b56dc28c6ffad7fe42fbc0eccb8f85/multest) の乗除算各 917,504 組、直接・間接 HDMA の走査線別出力、途中で有効になる HDMA、通常 DMA のフィールドをまたぐ進行、同じチャンネルの HDMA による通常 DMA の中断と次チャンネルの完走、HDMA 転送表の A バス制限、DSP-1 連続出力を使った行数保持中の表読み出し | 命令内の内部サイクル位置、競合時の最終バイトとクロック境界、特殊チップとのバス共有には近似が残る。乗除算 ROM は第 1 入力を 0 から 5,081 刻みで 16 ビットに収めた最初の 14 通りに限定し、第 2 入力は全 65,536 通りを検査する |
| NTSC / PAL | 通常・インターレースのフィールド長、短い走査線と長い走査線、水平位置 323・327 のドット長、音声サンプル数、SETINI の表示行数変更に伴う NMI 発生位置（自作 ROM で 225 / 240 行目と同一フィールド内の再発生を検査） | フィールド途中のインターレース切替、表示行数変更と自動読み出し開始が同時のときの実機比較、CPU の命令内でカウンタを読み取る時刻 |
| PPU | PPU1 / PPU2 個別のオープンバス、表示中の VRAM アクセス制限、OAM と CGRAM の独立したラッチ、BG1～4 で共有する横スクロール下位 3 ビットと縦書き込みの分離、Mode 5 / 6 の走査途中の横スクロール、BG、OBJ の枚数とタイル数の制限、OBSEL 6・7 のインターレースと上下反転、優先順位の回転、X=-256 のタイル消費、色演算、ウィンドウ、Mode 7、EXTBG の独立した水平モザイク、走査途中の垂直モザイク開始、Mode 5 / 6 のモザイク幅とインターレース時の背景行（両フィールドで 224 / 239 行、縦スクロールとモザイクの有無）、smalltext の ROM 内画像と 512×478 全画素の照合、水平モザイクの幅変更とレイヤー切替、Mode 0〜6 の画素保持、Mode 7 の変換前の横座標保持、描画スキップ時の CGRAM 参照、高解像度と疑似高解像度の副画面色演算、512×478 の回帰、全 8 モードの両フィールド保持（NTSC / PAL、描画スキップ、Mode 5 / 6 と通常表示の混在）、224 行から 239 行に戻したときの下端、垂直帰線中の SETINI 変更後の表示サイズ、走査線途中の 256 / 512 切替、Mode 2 / 4 / 6 のタイル単位スクロール（Mode 6 の BG3 は 16×8・16×16 と 4 ページ境界を検査）、前の行での OBJ 選択とタイル読み出し、表示中の OAM と CGRAM のアドレス競合 | 各レジスタの反映遅延、バス競合の境界、機種別の輝度変化、高解像度の先頭画素、モザイク・オフセットの一部 |
| SPC700 / IPL | [全 256 命令のバス検査](src/test/scala/scsnes/SpcChecks.scala)、gilyon の命令試験、PeterLemon の 81 命令コード、タイマー、命令内のメモリアクセス、通常転送と高速転送の比較、外部 IPL のリセットベクタと ARAM の切替、単体 EXE での $FFD0 からの起動と $2140 経由の応答、TEST レジスタによる RAM 制御と分周、I/O からの命令実行 | 標準搭載の互換 IPL は実機とバイト列が異なる。大きなウェイト設定での実機の不安定さ、命令内のチップ間同期に制約 |
| S-DSP | 32 クロックの処理順、BRR の先読み、ガウス補間、発音開始、[8 声の ENVX 公開順、ADSR の全段階、GAIN の 4 変化モードと全 32 レート](src/test/scala/scsnes/EnvelopeSuite.scala)、左右の FIR、エコーの長さと位置、ノイズ、公開ゲームの PCM 出力 | すべてのレジスタの更新タイミングを実機と比較できてはいない |
| [ターボファイルツイン](https://snes.nesdev.org/wiki/Turbo_File_Twin) | STF の識別、転送開始と終了、反転読み出し、128 KiB 境界、TFII のロックと 4 バンク、書き込み保護、ファイル復元、日英メニュー。[Turbo File Manager](https://code.novasquirrel.com/Maffi/TurboFileManager/releases/tag/2026-06-22) を[自動操作](src/test/scala/scsnes/TurboFileChecks.scala)して両形式の初期化、STF 再起動、別バンクから WRAM への 256 バイト転送を検査 | 実機および市販ゲームで未検証。電池切れ、非整列の終了時に起こる実機のデータ破損は再現しない。機器 1 台を共有 |
| 入力 | 4 系統の自動読み取り途中の値とビジー信号、SETINI による開始時刻の変更（128 位相 × 5 時点、NTSC / PAL の自作 ROM）、SDL 仮想パッドの再割り当てと着脱、マルチタップ、[NTTデータキーパッド](https://snes.nesdev.org/wiki/NTT_Data_Keypad) の 32 ビット転送・全 15 追加キー・自動読み取り後の手動読み取り、[純正マウスの感度3段階](https://snes.nesdev.org/wiki/Mouse)と停止時の方向保持、スコープ、Justifier の2丁分の入力と交互の座標ラッチ | 物理パッドの試験は手動。転送中のストローブ競合は実機未検証。マウスは1台。2丁目はキーまたはパッドで操作。マウスの物理移動距離からの換算と光線銃の検出は近似。NTTデータキーパッドは 1 台、実機未検証。通信モデムやその他のキーボード型機器は未対応 |
| 通常カートリッジ | LoROM / HiROM の起動と SRAM、小容量 LoROM の RAM ミラーへの CPU 書き込み・DMA 読み出し・再読み込み、ExLoROM と ExHiROM の合成 ROM、ZIP、分割 ROM（.1〜.9）、各部のコピーヘッダ、Type 1・Type 2・GD24 の復元とセーブの共有、単体 EXE での Type 2 バンク読み出し | 通常 LoROM の $70～7D・$F0～FF バンク上半分の RAM ミラーは基板情報がないため、種類 01/02・実容量とヘッダ容量がともに 2 MiB 以下・RAM 32 KiB 以下で推定。Type 2 は手動指定のみ。ヘッダが曖昧な ROM、特殊基板のミラー配置、ExLoROM と ExHiROM の実ゲーム |
| Super FX | GSU テスト 40 本と OpenSNES のデモ 2 本、分岐遅延と IRQ、両クロック設定の命令フェッチ、キャッシュ境界と RAM 読み出しの待機、R14 の非同期 ROM 読み出しとバンク切り替え、RAM 書き込みバッファと後続命令の待機、2 段のピクセルキャッシュと全 4 モードの PLOT/RPIX | バス競合や描画の厳密なタイミング、実ゲーム |
| SA-1 | リセット、本体と SA-1 の読み取りポート分離、$50～5F の SA-1 専用 BW-RAM ミラー、RAM 非搭載時のオープンバス、[可変長ビット読み出し](https://sneslab.net/wiki/SA-1_Hardware_Behavior) の偶数境界・ROM ミラー・手動と自動シフト（1～16 ビット）、$60～7F のビットマップ（2・4 bpp）、BW-RAM の書き込み保護、通常 DMA のバイト単位の進行・中断・完了割り込み、RAM 間の CPU 優先並行実行と WAI 復帰、タイプ1・2のタイル変換（2・4・8 bpp）と本体 DMA 経由の転送、タイプ1の BMAPS 経由の転送と変換前の BW-RAM の保存・復元、タイプ2の BRF 交互選択・16 行折り返し・SA-1 命令列による書き込み・VRAM の画素復元、[除算の実測値](https://sneslab.net/wiki/SA-1_Hardware_Behavior) 8 組とゼロ除算、通常乗算の確定待ち（5 サイクル、I-RAM 上の STA・NOP・LDA で検査）、40 ビット積和の正負の境界、割り込み、通常・リニア両モードでの水平・垂直・同時比較と解除、タイマー割り込みによる WAI 復帰、実行時間の分割によらない ROM 競合解除、[FastROM](https://sneslab.net/wiki/SA-1_Hardware_Behavior#FastROM) 読み出し時の SA-1 CPU 停止と再開、通常 DMA の除外、ベンチマークとデモの進行 | 乗算途中のビット変化（確定までは前の値で近似）、除算・積和の待ち時間、積和のオーバーフロー判定の実機比較、BRF 末尾の重複書き込み時の実機挙動、FastROM 停止時のタイマー・演算器・SA-1 内部 DMA の実機比較、CPU と DMA の同一 RAM 競合、転送時間、ベンチマーク数値の実機一致、実ゲーム |
| DSP-1 / DSP-2 | DSP-1 の内蔵データ読み出し（4 コマンドで各 2,048 バイトを照合）、固定小数点三角関数（半径 −32768 で全 65,536 角度の出力ハッシュを照合）、逆数（全 65,536 係数と各1指数）、DSP-1 / 1A と 1B の距離補間（各 65,536 組、ROM ごとに手動選択）、2D / 3D 回転、行列 A / B / C、姿勢角更新（両コマンドで各 8,192 組と特異点付近を照合）、固定小数点の透視投影（座標と倍率を 4,608 組で照合）、カメラ設定・ラスタ・地面座標変換（2,048 組の出力ハッシュと角度・走査線の境界）、デモ、DSP-2 のタイル変換・透過合成・反転・乗算・縮小 | コマンド単位で近似。実機との演算精度の比較、実ゲーム |
| ST018 | ARMv3 の演算とシフト、条件、乗算、スタック、バンク、例外、ARM コアの IRQ / FIQ 受付と復帰、32 ビット構成での 26 ビット互換モード（R15、バンク、例外復帰、ベクタアクセス時のデータアボート）、命令先読み、RAM 実行時の未割り当て領域の読み出し、24 ビットタイマーのカウント、非整列アクセス、65C816 との双方向通信、リセット | 実ファームウェアとゲームは未検証。タイマー満了時の信号は不明で、割り込み入力との接続、例外ベクタの切替は未再現。26 ビット固定構成は未実装。クロックと待ち時間は近似 |
| NEC uPD77C25 / uPD96050 | DSP-1〜4、ST010 / 011 の各ポートに自作命令列を接続。65C816 との通信、8 / 16 ビット転送、演算、条件分岐、上位ページ呼び出し、共有 RAM の復元 | チップ固有の実ファームウェアとゲームの組み合わせは未検証。ST010 / 011 の区別は ROM サイズから推定。シリアル端子などの未接続信号は未再現 |
| S-DD1 | 固定 DMA で 16 形式を各 512 バイト検査。ページ切替、通常転送、要求ビット | 人工データによる検証。実ゲーム、特殊なバンク配置 |
| CX4 | 65C816 から HG51B を起動。24 ビット演算、48 ビット積、分岐とページ呼び出し、割り込み、DMA、キャッシュ、演算テーブル全体の SHA-256 | 実ゲーム、ROM のバス競合、キャッシュ境界、演算と割り込みのタイミング |
| SPC7110 / RTC-4513 | 3 モード各 4 本の人工入力を 4 KiB ずつ検査。3 MiB データ ROM の末尾チップのミラー（直接・間接読み出し、圧縮データの参照と展開）、符号付きステップ、行指定、DMA、乗除算、合成した CPU プログラムからの状態監視、DRAM リフレッシュ・HDMA 中の除算と通常 DMA 中の RTC 応答。時計の停止、丸め、12 時間表示、うるう日、保存と復元 | 実ゲーム、処理時間と同時実行の精度、時計の発振と割り込み、無効な BCD 日付 |
| OBC1 / S-RTC | スプライト属性の詰め込み、作業領域切替、時刻の読み書き、うるう日と再起動後の復元 | 実ゲーム、無効な日時、時計の発振誤差や PC の時刻変更 |
| スーファミターボ | 合成 BIOS から 65C816 が A を起動して B を読み、両方の SRAM に書き込む。単独・結合・ZIP・入れ替え・同一タイトルのセーブ分離と EXE への 2 本指定 | 実 BIOS と市販ミニカセットの組み合わせは未検証。BIOS 単体の起動は対象外 |
| サテラビュー / BS-X | 合成 BIOS とパック間の実行切替、MCC の 4 ページと上下バンク、512 KiB PSRAM、32 KiB SRAM、Type 1 フラッシュの識別・書き込み・消去・保存、LoROM / HiROM / SA-1 のデータパック、時刻と 2 系統の受信、キューあふれ、DMA、単体 EXE からの SRAM 保存 | 市販 BIOS・実ゲームは未検証。MCC の IRQ、Type 2 専用コマンド、書き込み時間、シリアル EEPROM の識別番号は仮値。サウンドリンクはローカル録音のみ。受信間隔は近似 |
| スーパーゲームボーイ | 公開診断 6 本と Tobu Tobu Girl の Plains 序盤を 65C816 と SM83 の両方で実行。ICD2 のパケット・4 行バッファ・4 人分の入力ポート、4 人分の識別と入力、色指定、プレイヤー配色と PAL_PRI、ICON_EN の配色・ボタン設定・受信制御、市販版での [OBJ_TRN の無視](https://eldred.fr/pandocs/SGB_Command_Prototype.html)、背景枠、楽譜転送、65C816 と SPC700 へのプログラム転送、MBC1 / 1M / 2 / 3 / 5、RTC と SRAM、LCD の表示位置、ステレオの分離、合成 BIOS と GB 起動 ROM、単体 EXE | 実 BIOS・市販ソフトは未検証。内蔵ホストのシステムメニュー、標準枠などは未対応。LCD 転送時間、実機の起動時刻、STOP、競合、音質には近似が残る。通信ケーブルや振動は未対応 |
| Windows 配布版 | 日英切替、ポーズ、コントローラ画面。Java が PATH にない状態で単体 EXE を起動、公開 ROM の指定起動と終了、展開先の削除 | 実機の画面・スピーカー・USB の確認は手動 |

DSP-3 / 4、ST010 / 011、ST018 は対応するファームウェアが必要。

[$2198 の EEPROM](src/main/scala/scsnes/BsEeprom.scala) は [2913C の仕様書](https://wiki.superfamicom.org/uploads/DSAIHSC00047710.pdf) を参照。前半 32 ワードは保護し、仮の識別番号とチェックサムを格納する。読み出し、連続読み出し、書き込み許可と禁止、単語と一括の書き込みと消去、再接続後の復元を検査する。書き込みは選択解除時に反映し、ビジー時間は約 4 ms と仮定した。実機の信号との照合は未実施。

[サウンドリンク](src/main/scala/scsnes/SoundLink.scala) は [受信機のレジスタ仕様](https://wiki.superfamicom.org/satellaview-registers) に基づき、$2197 の初期値と消音、録音の時間経過、左右別の飽和加算と再生終了を合成 WAV で検査する。[シリアル端子の仕様](https://patrickjohnston.org/ASM/ROM%20data/snestek.htm) を参考に $2199 の選択、クロック、24 ビットの応答、音声 1・2 と 3・4 の切替を検査する。クロックのエッジは仮定。$2194 のビット 0 で両ストリームの新規受信を制御する。停止時も受信済みのデータは読み出せる。BIOS を介さない直接起動では受信を有効にして開始する。$2196 のビット 0・3 は $2194 の下位 2 ビットのいずれかが有効な間、約 1/600 秒ごとに同時に反転すると仮定した。実機の周期と位相は未検証。MN88821 の選局以外の設定と放送スケジュールは未再現。

### ROM の並び順

ExLoROM は [Snes9x の Jumbo LoROM 配置](https://github.com/snes9xgit/snes9x/blob/master/memmap.cpp#L2668-L2677) を参考に、$407FC0 のヘッダを持つ通常基板を対象とする。6 MiB と 8 MiB で、$00 から $80 への長距離ジャンプ、$40 のデータ読み出し、$70 と $F0 の SRAM 共有、$7E の WRAM を検査する。特殊チップ搭載基板や異なるバンク配置は未検証。

[並び順の変換](src/main/scala/scsnes/RomLayout.scala) は [Snes9x のメモリ配置](https://github.com/snes9xgit/snes9x/blob/master/memmap.cpp#L782-L879) を参考に、読み出し元のアドレスを Scala で計算する。Type 1 は 64 KiB の倍数、Type 2 は 1 MiB の倍数、GD24 は 3 MiB のイメージに対応。Type 2 は先頭バンクが動かず、ヘッダやチェックサムで区別できないため手動で指定する。3 MiB の GD24 と Type 1 では [末尾 1 MiB を重複させたチェックサム](https://snes.nesdev.org/wiki/ROM_header#Checksum) を使う。チェックサムが同じ場合や改変された場合は誤判定しうる。

[合成 ROM の検査](src/test/scala/scsnes/RomFilesSuite.scala) で復元後の全バイト、マッピング、バンクをまたぐ読み出し、SRAM の共有を確認する。単体 EXE は Type 2 のファイルを起動し、別のバンクから読み出した値が通常版のセーブ先にあることを確認する。実際のコピー機で作ったファイルは未検証。

[Mooneye の検査](src/test/scala/scsnes/MooneyeChecks.scala) は [2024 年 9 月版](https://github.com/Gekkio/mooneye-test-suite/tree/443f6e1) の SGB に該当する acceptance 67 本と emulator-only 28 本を使用する。ICD2 のリセット解除とクロック供給から始め、各 ROM のシンボルで指定された終了ループと B・C・D・E・H・L の合格値を確認する。この検査では SNES 側の画面は使わない。OAM DMA の開始・終了と再開、割り込み処理中の IE 書き換え、LCD の読み書きの境界、スプライト 105 配置による転送時間などが対象。MBC1M のバンク配線は [Pan Docs](https://github.com/gbdev/pandocs/blob/master/src/MBC1.md) を参考にした。

GB 側の起動 ROM がないときは、ヘッダの送信を模擬してからゲームを実行する。ビットが 1 のときは 0 のときより送信が 1 M サイクル短い。先頭 5 パケットの送信時間の差は垂直帰線待ちでなくなると仮定し、最後の 16 バイトのビット数を使って分周器の位相を求める。定数は Mooneye の `boot_div-S` と `boot_div2-S` の 2 ケースで調整した。この 2 本は回帰の検出用であり、任意のヘッダに対する起動時間を実機と照合したわけではない。

[SM83 の命令検査](src/test/scala/scsnes/Sm83Checks.scala) は [SingleStepTests/sm83](https://github.com/SingleStepTests/sm83/tree/f9c30210245dd691661db39f5ace022c465ecc2f) の命令 500 種 × 1,000 件で、レジスタ・フラグ・PC・SP・IME、メモリの結果と M サイクルごとの読み書きの方向、アドレス、データを比較する。フラットな 64 KiB メモリでのテストで、STOP と HALT には休止中の 2 サイクルも含む。比較データは実機の測定値ではない。STOP からの復帰、EI 後の割り込み、RETI は別の連続実行テストで検査する。

[スーパーゲームボーイの単体テスト](src/test/scala/scsnes/SgbSuite.scala) では独自の 65C816 プログラムが GB 側をリセットから解放し、ICD2 の $7800 から WRAM に 320 バイトずつ転送した後、垂直帰線期間に VRAM を更新する。SM83 のプログラムが読み取った入力はセーブデータで照合する。[公開診断の検査](src/test/scala/scsnes/SgbChecks.scala) では合格表示を目視した 256×224 の画面を基準にし、`mem_timing-2` と `dmg_sound` は診断 ROM 自身が RAM に書いた結果も検査する。音源 12 項目は CPU から観測できる振る舞いを検査する。アナログ波形の一致は検査しない。

[内蔵ホスト](src/main/scala/scsnes/SgbHost.scala) は GB ヘッダの $0146 が $03、$014B が $33 の場合に SGB コマンドを処理する。[Pan Docs の転送仕様](https://github.com/gbdev/pandocs/blob/728441ad545534989550d3f6c39782af43800b3b/src/SGB_VRAM_Transfer.md) に沿って ICD2 の LCD データから 4 KiB を復元する。実機で複数フレームかかる転送は次の LCD フレームでまとめて処理する。画像本体は 65C816 と DMA で BG3 に運び、色・属性・マスク・BG1 の枠は Scala 側でフィールド境界に反映する。実 BIOS の読み込み時はこの補助処理を使わない。

[内蔵ホストのテスト](src/test/scala/scsnes/SgbHostSuite.scala) はパレット、複数パケットの領域指定、画面の静止と消去、タイルの上下左右反転、WRAM 転送と JUMP 後の NMI、SPC700 の転送プログラムを検査する。4 人用はポート 2 のマルチタップで検査する。SM83 が MLT_REQ を送り、各パッドの識別番号・方向・ボタンを SRAM に記録する。P15 の立ち上がりで次のパッドに移る挙動は [Pan Docs](https://github.com/gbdev/pandocs/blob/728441ad545534989550d3f6c39782af43800b3b/src/SGB_Command_Multiplayer.md) と [入力テスト](https://github.com/CasualPokePlayer/test-roms/blob/sgb-mlt-test/src/intro.asm) を参照した。物理パッド 4 台の同時操作は未検証。

[音源処理](src/main/scala/scsnes/SgbSound.scala) は [SOU_TRN と SOUND](https://github.com/gbdev/pandocs/blob/728441ad545534989550d3f6c39782af43800b3b/src/SGB_Command_Sound.md) に対応する。転送された楽譜の再生には [N-SPC](https://sneslab.net/wiki/N-SPC_Engine) の命令の一部と自作のループ波形を使い、エミュレートした S-DSP の 8 音を駆動する。一部の変調やフェード、音色、効果音、エコー、音源プログラムへの制御の引き渡しは近似。公開ソフト 3 本の追加検査では Magic Screen の画面と移動後の描線、DMG vs. Super Game Boy の初期配色と効果音、SGB SOU_TRN demo の楽譜・音程変化・一時停止・別の曲への切替を確認する。2 曲目は 2,400 フレーム再生し、左右の PCM の絶対値がともに 256 以下の状態が 60 フレームを超えて続かないことを検査する。繰り返しの先にあるタイを見落として音が切れる不具合の回帰テストも含む。実機の音声サンプルとの一致や全曲再生は検査しない。

設計の参考にした資料は [Fullsnes の ICD2](https://problemkaputt.de/fullsnes.htm)、[Pan Docs の命令表](https://github.com/gbdev/pandocs/blob/master/src/CPU_Instruction_Set.md)、[SGB のコマンド送信](https://github.com/gbdev/pandocs/blob/master/src/SGB_Command_Packet.md)、[起動時の状態](https://github.com/gbdev/pandocs/blob/master/src/Power_Up_Sequence.md)、[音源の詳細](https://github.com/gbdev/pandocs/blob/master/src/Audio_details.md)、[SameBoy のヘッダ送信処理](https://github.com/LIJI32/SameBoy/blob/master/BootROMs/sgb_boot.asm)。ホスト側の内蔵プログラムと GB 側の処理は Scala 3 で実装し、市販ファームウェアを同梱しない。

[サテラビューのテスト](src/test/scala/scsnes/SatellaviewSuite.scala) では、実 BIOS も放送データも使わず、合成した 65C816 プログラムと受信パケットを使う。メモリ配置は [ares の MCC](https://github.com/ares-emulator/ares/blob/master/ares/sfc/coprocessor/mcc/mcc.cpp) と [SA-1 の ROM バンク選択](https://github.com/ares-emulator/ares/blob/master/ares/sfc/coprocessor/sa1/rom.cpp)、フラッシュの操作とキューは [Fullsnes](https://problemkaputt.de/fullsnes.htm#snescartsatellaviewsatellitereceiverminiflashcard) を参考にした。ローカル放送ファイルの命名とチャンネル 0 の時刻形式は [Snes9x の BS-X 処理](https://github.com/snes9xgit/snes9x/blob/master/bsx.cpp) に合わせた。ファイルの先頭と末尾からステータスを生成し、毎秒約 600 フレーム（1 フレーム 22 バイト）で供給する。受信機の有無と B バスの読み書きはゲーム本体のマッパーから独立させている。

[BS Demo Memory Pack](https://github.com/Krokodyl/bsdemo-mpack/tree/0ff55cce8f0ca0807bad3911b7fbf9d0dc84f9fe) は BIOS なしで起動し、上、A の順に押して時刻を表示する。CI では受信機にテスト用の時計を接続し、`02/29 23:59:59` と 1 秒後の `03/01 00:00:00` を上下 2 枚のタイルから読み取る。最後に A で時刻表示を消す。デモの「Exit to town」「Reboot BIOS」は BS-X BIOS のコードに戻る機能で、直接起動では使えない。

[BeagleSatella](https://github.com/hendersa/BeagleSatellaviewTestRom/tree/d3de8564e4c46db83116f7c2926ca61e42b90a77) を通常のカートリッジとして起動し、受信機を接続する。START で表示を切り替え、B でビットを編集し、Y で書き込み、X と SELECT で読み直す。テスト側から受信レジスタへの書き込みは行わず、2 系統のチャンネル番号がそれぞれ 128 と 64 になることをレジスタと VRAM の両方で検査する。

[RomFilesSuite](src/test/scala/scsnes/RomFilesSuite.scala) で通常版と分割版のセーブの共有、ZIP 内の順序と欠番、サイズ制限、LoROM / HiROM / ExHiROM の RESET 後の実行を検査する。Type 1 は [Snes9x の並び順](https://github.com/snes9xgit/snes9x/blob/master/memmap.cpp) を参考に、32 KiB ページが奇数番、偶数番の順に格納された場合を想定する。ヘッダ、RESET ベクタ、先頭命令などの評価が十分高く、通常の並びより有力な場合だけ並べ直す。同点では通常の並びを優先する。連番の途中が欠けていればエラーを出す。末尾の分割数が不明な場合、最後の部分の欠落は検出できない。

表示中に CPU や DMA が描画設定を書き換えると、その時点までの画素を確定する。水平位置 22 から 256 ドットを描画し、高解像度では 1 ドットが 2 画素になる。CGRAM は位置 22〜273 で描画側が選んだパレット番号を使う。色を読み書きするときは描画を省略するフレームでも必要な画素を計算する。境界は [Mesen の PPU 実装](https://github.com/SourMesen/Mesen2/blob/master/Core/SNES/SnesPpu.cpp) を参考にした近似で、サブ画面とメイン画面を切り替える半ドットの位相までは再現していない。

スプライトは [ares の OBJ 処理](https://github.com/ares-emulator/ares/blob/master/ares/sfc/ppu/object.cpp) を参考に、次の行に表示する候補を 2 ドットに 1 個ずつ選ぶ。先頭 32 個から逆順に最大 34 枚の 8 画素幅のタイルを読み、描画時にその時点の優先順位とパレットを適用する。表示中の OAM ポートは処理中のオブジェクトに向く。強制ブランク中の選択やタイルの読み飛ばし、OAM の優先順位回転とポート操作の組み合わせには実機確認の余地がある。

`$2100`（INIDISP）に書き込む直前のバス値によって、輝度や強制ブランクが一瞬変化する現象を 1 ドットと仮定する。[テスト作者の実機での観察](https://forums.nesdev.org/viewtopic.php?p=265225#p265225) を基に、輝度低下とスプライトの欠けを別に検査する。実機ごとの発生率、アナログ輝度、電源投入時の位相、フラッシュカート固有の影響は再現していない。

VRAM ポートの先読みと書き込みは、強制ブランク中と垂直帰線期間中に限って VRAM にアクセスする。[ares の PPU 処理](https://github.com/ares-emulator/ares/blob/master/ares/sfc/ppu/io.cpp) も参考に、表示期間中は先読み結果を 0 とし、書き込みが無効でもアドレスを進める。224 行と 239 行の境界、強制ブランク解除前の先読み、2 フィールドにまたがる DMA の書き込み範囲を検査する。切り替え直後の数クロックの動作は実機未検証。

パッドの自動読み取りは [Fullsnes](https://problemkaputt.de/fullsnes.htm) に従って、224 行表示の初回は垂直帰線期間の先頭から 298 マスタークロック後に開始する。以後も 256 クロックの分周をフィールド間で維持する。[ares のタイミング処理](https://github.com/ares-emulator/ares/blob/master/ares/sfc/cpu/timing.cpp) も参考に、データの取り込みとレジスタへの反映を 128 クロックずらした。テストでは開始前、ストローブ中、各ビットの反映直前と直後、4,224 クロック後の終了を検査する。SETINI の書き込みと開始が同じクロックの場合は読み出し開始を先に処理する。開始済みの転送は継続し、変更後の開始時刻が未来なら再度読み出す。

[KungFuFurby の診断 ROM 集](https://github.com/rmstdope/snes-test-roms/tree/17b401c2695b54f2dff35e0bca6995217181f100/KungFuFurby-test-ROMs) の 13 本を [TimingChecks](src/test/scala/scsnes/TimingChecks.scala) で検査する。`snes_test_tsc` は画面の Passed を確認する。割り込みの単体診断は `demo_irqtest`、`demo_nmitest`、`test_irq`、`test_nmi`、`test_irqb`、`test_irq4200`。中断された命令の先読みでカウンタや WRAM のポートに生じる副作用も対象。比較器の遅延やラッチの解除は [ares の IRQ 処理](https://github.com/ares-emulator/ares/blob/master/ares/sfc/cpu/irq.cpp) と [WDC65816 のバス処理](https://github.com/ares-emulator/ares/blob/master/ares/component/processor/wdc65816/memory.cpp) も参考にした。

リセット直後は偶数フィールドから開始し、[5A22 の起動処理の参考実装](https://github.com/ares-emulator/ares/blob/master/ares/sfc/cpu/cpu.cpp) に基づいて 186 マスタークロック後に最初の命令を読む。`irq.smc` と `nmi.smc` の計測結果を各 4,096 バイトの比較表と照合する。`test_irq4209` は測定専用なので、割り込みを設定した 32〜47 行の各行で 2 回のカウンタ読み取りが成功し、その間隔が 75 または 76 ドットであることを確認する。

同じ診断集の `test_hdma`、`test_hdmasync`、`test_hdmatiming` も CI で実行する。`test_hdmasync` は 256 通りのチャンネル選択を 2 通りの開始時刻で測る。全 2,048 バイトを照合し、先頭の値は診断 ROM が CPU バージョン 2 に対して指定する $0085 を使う。`test_hdmatiming` は自己判定の対象となる 64 バイトに加え、通常 DMA と HDMA が重なる 4 パターンの 32 バイトも照合する。転送開始の同期は [Anomie のタイミング資料](https://wiki.superfamicom.org/timing) と [ares の DMA](https://github.com/ares-emulator/ares/blob/master/ares/sfc/cpu/dma.cpp) を参照。HDMA が中断した通常転送の再開には、上記の測定値から 8 マスタークロックの待ち時間を仮定した。全条件での実機計測は行っていない。

## 再現手順

Windows x64、PowerShell 7、JDK 25 で `./ci.ps1` を実行する。手元の市販 ROM とセーブは使わない。テスト対象は [HardwareSuite](src/test/scala/scsnes/HardwareSuite.scala)、[St018Suite](src/test/scala/scsnes/St018Suite.scala)、[SufamiSuite](src/test/scala/scsnes/SufamiSuite.scala)、[NecSuite](src/test/scala/scsnes/NecSuite.scala)、[Cx4Suite](src/test/scala/scsnes/Cx4Suite.scala)、[Spc7110Suite](src/test/scala/scsnes/Spc7110Suite.scala)、[RomChecks](src/test/scala/scsnes/RomChecks.scala)、[AudioChecks](src/test/scala/scsnes/AudioChecks.scala)、[PpuChecks](src/test/scala/scsnes/PpuChecks.scala)、[HardwareChecks](src/test/scala/scsnes/HardwareChecks.scala)、[ChipChecks](src/test/scala/scsnes/ChipChecks.scala)、[UiProbe](src/test/scala/scsnes/UiProbe.scala) と [単体 EXE の検査](packaging/Test-Standalone.ps1) で確認できる。

[2010 年の音源診断 ROM](https://github.com/rmstdope/snes-test-roms/tree/17b401c2695b54f2dff35e0bca6995217181f100/jonasquinn-test-roms/blargg_2010-03-14) のうち 10 本は Passed を検出する。残る `test_speed` と `test_timer_speed3` は自己判定がないため、Done を確認し、TEST レジスタ 12 設定の測定値をそれぞれ期待値と比較する。分周とタイマーの関係には [ares の S-SMP](https://github.com/ares-emulator/ares/tree/master/ares/sfc/smp) も参照した。

[blargg の音源テスト](https://github.com/rmstdope/snes-test-roms/tree/17b401c2695b54f2dff35e0bca6995217181f100/blargg-spc-6) では `spc_timer`、`spc_mem_access_times`、`spc_dsp6` の PASSED TESTS と完了ポート値を確認する。`spc_dsp6` は再生中の BRR 書き換えを含み、9,400 フレーム後に最終項目 `Timing/Voice/V9 envx` の表示も検査する。2 サンプルごとの発音開始と 4 サンプルごとの音量更新の位相は単体テストでも検査する。`spc_smp` は既定の互換 IPL では `verify IPL ROM` で実機のバイト列と一致しないため、元の ROM はこの見出しまでの進行を検査する。別の実行では、SHA-256 を固定した配布版の 4 KiB 単位のテストから IPL 照合だけを外した 18 項目をメモリ上で構成する。各項目のコードと期待値は変更しない。メモリ、PC、スタックの折り返し、乱数を使ったタイマー試験を含む全 18 項目の見出し、合格表示と完了ポートを照合する。この結果は元の ROM 全体の合格を意味しない。PeterLemon の 7 本は各命令コードで PASS が 2 件以上表示され、5 フレームごとの観測で FAIL がないことを検査する。

[RasterSuite](src/test/scala/scsnes/RasterSuite.scala) は走査線途中のポート操作と CPU 命令で画素や状態フラグを検査する。[RasterChecks](src/test/scala/scsnes/RasterChecks.scala) は [固定版の公開診断](https://github.com/rmstdope/snes-test-roms/tree/17b401c2695b54f2dff35e0bca6995217181f100) から [47 本](project/raster.sha256) を使用する。全フレームを描画する場合と最終フレームだけを描画する場合で、各フレームの実行位置、WRAM、PPU レジスタ、VRAM、CGRAM、OAM と最終画像を照合する。表示制御と HDMA の 17 本は対照画面との違いや変化する領域を調べる。VRAM と Mode 7 の 18 本は転送方式を変えた画像の一致や行・列の境界を検査する。残り 12 本は文字、ウィンドウ、スクロール、スプライトの画面をこの実装の画像ハッシュと照合し、回帰を検出する。実機画像との完全一致は判定しない。

[NESER の公開 ROM](https://github.com/rmstdope/snes-test-roms/tree/17b401c2695b54f2dff35e0bca6995217181f100) 41 本はテスト用の絵柄とレジスタ設定を基に期待値を計算する。解像度切替は 100 行目の境界を含む全画素、色演算は各色の組み合わせ、スプライトは表示範囲・重なり・折り返しなどを検査する。画面の縦方向は非インターレース時に 224 行で比較する。

タイル単位のスクロール 6 本は説明と異なり起動後の BG3VOFS が −1 だった。このままの出力を部分検査した後、テスト側で BG3VOFS に 0 を書いてから次の画面全体を検査する。ROM のバイト列は変更しない。[SNESdev の説明](https://snes.nesdev.org/wiki/Offset-per-tile) に沿って、BG3 のタイルサイズが 16×16 のときは縦位置に 8 を足してから行番号を求める。

画面ハッシュはこの実装の目視確認済みの出力を基準にする。変更時には画像を見比べ、変更の理由を調べてから基準を更新する。S-DD1 のハッシュは固有のゲームデータを使わず、同一の人工入力を別途 [Snes9x のデコーダ](https://github.com/snes9xgit/snes9x/blob/master/sdd1emu.cpp) に渡して取得した。CI と製品には比較用デコーダを含めていない。

ARMv3 の演算テストは疑似乱数で構成した 4,096 命令を [Unicorn](https://github.com/unicorn-engine/unicorn/releases/tag/2.1.4) の ARM モードでも実行し、各命令直後の R0〜R7 と NZCV をリトルエンディアンの 32 ビット値で連結した SHA-256 を照合する。CI に必要なのは比較値のみ。ST018 の起動遅延と通信レジスタは [ares の ARM DSP](https://github.com/ares-emulator/ares/tree/master/ares/sfc/coprocessor/armdsp) も参考にした。起動時の 65,536 クロックは実測値ではない。

SPC7110 の比較値も同じ方法で [Snes9x の SPC7110 デコーダ](https://github.com/snes9xgit/snes9x/blob/2971061cf07fdc6fc7d18883edf4e648eb16a6d2/spc7110dec.cpp) から取得した。レジスタの動作は [実装間で解釈が異なる点](https://github.com/gufranco/snes-spc7110-python/blob/main/OPEN-QUESTIONS.md) を確認し、行指定とストライド、先読みの更新、演算の待ち時間には [ares の SPC7110](https://github.com/ares-emulator/ares/tree/master/ares/sfc/coprocessor/spc7110) と同じ解釈を採用した。これらのタイミングは実機での計測値ではない。

CX4 の 1,024 語の内部テーブルは逆数、平方根、三角関数から生成し、HG51B の命令で読み出した値を [higan の公開チェックサム](https://higan.readthedocs.io/en/latest/guides/import/) と照合する。命令とレジスタの調査では Fullsnes と [ares の HG51B](https://github.com/ares-emulator/ares/tree/master/ares/component/processor/hg51b) を参照した。

[SingleStepTests/65816](https://github.com/SingleStepTests/65816/tree/307c63f5673c8c6b861c52f71ddb89212a227480) の全 5,080,400 件を CI と `./build.ps1 -HardwareTests` で検査する。初回は約 476 MB の ZIP を取得する。16 MiB の平坦なメモリ上でレジスタ、フラグ、対象 RAM、サイクル数、有効な読み書きの順序・アドレス・値を照合する。無効サイクルの端子値、実機のマスタークロックや割り込みは対象外。WDM の第 2 サイクルは比較元で無効だが、SNES の test_hdmatiming に合わせて読み出し時間を確保し、方向とアドレスを検査する。MVN / MVP は転送完了まで実行する。WAI / STP は停止状態を確認し、停止後の端子未接続の 1 サイクルを命令時間から除く。E モードの非整列 (dp,X) でページ境界をまたぐ 264 件は [ares のページ折り返しの記述](https://github.com/ares-emulator/ares/blob/master/ares/component/processor/wdc65816/memory.cpp) に合わせてポインタ上位バイトの配置と期待アドレスを変更する。両モードの境界は別途、異なるデータを置いた単体テストでも検査する。

[SingleStepTests/spc700](https://github.com/SingleStepTests/spc700/tree/67d15f492b2740964abd4efd1229e0ec9c342228) の全 256 命令 × 1,000 件を CI と `./build.ps1 -HardwareTests` で検査する。64 KiB の平坦なメモリを使い、レジスタ、フラグ、対象 RAM、各サイクルの待機・読み書きとアドレス、比較元に値がある場合はデータも照合する。SLEEP / STOP は停止後の読み出しと待機も 2 組検査する。IPL、タイマー、DSP、I/O との連携は別途テスト ROM で確認する。
