# Lighthouse

このディレクトリの生成コード、デモ ROM 2 本、出力画像 2 枚は 0BSD で公開します。外部の画像、フォント、ゲームデータは使用していません。

Python 3 と Pillow のある環境で、このディレクトリから `python lighthouse.py` を実行すると、32 KiB の LoROM 形式で `sunset.sfc` と `night.sfc` が生成されます。どちらも起動時に DMA でパレットとタイルを転送し、Mode 1 の BG1 に風景を表示します。

## Zero-Clause BSD (0BSD)

Copyright (C) 2026 kmizu

Permission to use, copy, modify, and/or distribute this software for any purpose with or without fee is hereby granted.

THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
