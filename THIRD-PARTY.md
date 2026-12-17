# Runtime components

The emulator core in sc-snes is implemented in Scala. It uses no external emulator, game ROM, or console firmware image.

| Component | Purpose | Source and notices |
| --- | --- | --- |
| Scala 3.8.4 | Language and runtime | [scala/scala3](https://github.com/scala/scala3/tree/3.8.4), Apache 2.0, licenses/Scala.txt |
| OpenJFX 25.0.5 | JavaFX controls and graphics | [OpenJFX](https://openjfx.io/), [source](https://github.com/openjdk/jfx25u), GPLv2 with Classpath Exception, licenses/OpenJFX.txt |
| JNA 5.17.0 | SDL calls | [JNA](https://github.com/java-native-access/jna/tree/5.17.0), Apache 2.0 option, licenses/JNA.txt and licenses/Scala.txt (Apache 2.0 text) |
| SDL 2.32.10 | Joystick / controller input | [Windows x64 release](https://github.com/libsdl-org/SDL/releases/tag/release-2.32.10), zlib, native/SDL.txt and native/README-SDL.txt |

For the Windows app image, paths above are relative to the app subdirectory. The Java runtime is generated from the build JDK by jpackage. See runtime/legal in the app image.

SDL2.dll SHA-256 is B37740A72A7A9706216DF9F0134894BB7A850B356FD149398C67D874CBCFACB4. The upstream archive was SDL2-2.32.10-win32-x64.zip.

## Technical references

- [WDC W65C816S datasheet](https://www.westerndesigncenter.com/wdc/documentation/w65c816s.pdf)
- [Fullsnes hardware reference by Martin Korth](https://problemkaputt.de/fullsnes.htm)
- [SNES tests and notes about undocumented CPU behavior](https://github.com/gilyon/snes-tests)

- [Sprite evaluation order and limits](https://snes.nesdev.org/wiki/Sprites)
- [SNES_stuff test programs by Brad Smith](https://github.com/bbbradsmith/SNES_stuff/tree/3143bc8cf2b56dc28c6ffad7fe42fbc0eccb8f85)

The optional regression ROMs are downloaded into the build directory. They are excluded from the application image. The expansion tests use [PeterLemon's GSU tests](https://github.com/PeterLemon/SNES/tree/350b394e86ec5d62f600b5cbf64cdce3721bb6ef/CHIP/GSU), [SnesSpeedTest](https://github.com/VitorVilela7/SnesSpeedTest/releases/tag/v5.1), and [OpenSNES examples](https://github.com/k0b3n4irb/opensnes/releases/tag/v0.56.0).

The late-game playback test used a separate local copy of [Game Save #3 by shwqa, hosted by FantasyAnime](https://fantasyanime.com/saga/rs3saves.htm). Neither the save nor the commercial ROM is included.
