# NES.cljs

A Nintendo Entertainment System emulator written in ClojureScript, on a web page that lets you see inside the machine while a game runs.

**Play it at <https://dfornika.github.io/nes-cljs/>**

![Star Run playing on the left, with a live diagram of the console's chips and buses on the right](docs/images/schematic.png)

The CPU, picture chip (PPU), sound chip (APU) and cartridges are all this project's own code. [jsnes](https://github.com/bfirsh/jsnes) is included as a second emulator, for cartridge types ours doesn't have yet, for slower devices, and to check ours against.

## Playing games

Pick a game from **Samples**, or use **Open ROM…** (or drag and drop) for a `.nes` file, or a `.zip` or `.gz` with one inside. Files you open stay in your browser.

| | Player 1 | Player 2 |
|---|---|---|
| D-pad | Arrow keys | I J K L |
| A / B | X / Z | M / N |
| Start / Select | Enter / Shift | O / U |

- **Gamepads** work for both players, and touch screens get an on-screen controller.
- **Rewind** up to a minute by holding R (or L2), and fast-forward with F (or R2). Games running on jsnes can't rewind.
- **Speed** goes from 0.25× to 4×. Sound is muted at anything but 1×.
- Games' own battery saves aren't kept when you close or reload the page.

## Looking inside

Pause at any time, and step by one instruction, one line of the picture, or one frame. The tabs beside the screen show the machine as it runs:

| Tab | What it shows |
|---|---|
| **Schematic** | The chips and the buses between them, with live traffic if you switch it on |
| **Cartridge** | What the ROM's header says, and its SHA-1 |
| **CPU** | Registers, stack, disassembly and breakpoints, and which emulator is running |
| **PPU** | The picture chip's registers bit by bit, its scroll position, and where it is in the frame |
| **Sound** | Each channel's note, volume and waveform, with mute switches |
| **Code** | Which parts of the ROM have run as code or been read as data, and the subroutines found there |
| **Instructions** | A plain-English 6502 reference |
| **Memory** | CPU and PPU memory in hex, with a watch list |
| **Lens** | The game's variables by name, which you can edit |
| **Tiles**, **Sprites**, **Background**, **Palettes** | The graphics, decoded. Tiles can be painted on |

![The CPU tab with Star Run paused: registers, status flags, and disassembly using the game's own names](docs/images/cpu.png)

A **lens** is a small data file that says where a game keeps things, so that you see `tries-left: 20` and not `$003F = $14`. Several come with the site, and you can open your own: see [Writing a lens](https://dfornika.github.io/nes-cljs/lenses.html).

![The Lens tab showing named variables from Concentration Room beside the game](docs/images/lens.png)

## Supported cartridges

Cartridges contain different chips for switching memory in and out, numbered as iNES "mappers". NES.cljs's own console has these:

| Mapper | Name |
|---|---|
| 0 | NROM |
| 1 | MMC1 |
| 2 | UxROM |
| 3 | CNROM |
| 4 | MMC3 |
| 7 | AxROM |
| 9 | MMC2 |
| 66 | GxROM |

A game with any other mapper is handed to jsnes automatically, which adds 5, 11, 34, 38, 71, 79, 94, 118, 119, 140, 180, 240 and 241. The Cartridge tab says which mapper a game uses.

Mapper support is checked with test programs, and accuracy with public test ROMs. The [scoreboard](test-roms/README.md#how-we-do) lists what passes and what doesn't.

## Running it yourself

You need a JDK (CI uses 21), [Node.js](https://nodejs.org/) (CI uses 24) and the [Clojure CLI](https://clojure.org/guides/install_clojure).

```bash
npm ci
npm run dev
```

When the build finishes, open <http://localhost:9500>. The page reloads code as you edit it.

For a REPL connected to the page, leave that running and, with the page open, run:

```bash
npx shadow-cljs cljs-repl app
```

It starts in `nes.repl`, where you can read and write memory, step, set breakpoints, and compare snapshots. The top of [`src/main/nes/repl.cljs`](src/main/nes/repl.cljs) has a tour.

To build the site for publishing, run `npm run release`. The result is all of `resources/public`, which any static file server can serve. Pushes to `main` are published to GitHub Pages.

## Tests

| Command | What it does |
|---|---|
| `npm test` | Unit tests, in Node |
| `npm run test:jvm` | The portable (`.cljc`) tests again, on the JVM |
| `npm run test:roms` | Hardware test ROMs on our own console (takes a few minutes) |
| `npm run smoke` | Opens the built site in headless Chromium, plays the samples and uses the tabs |

The smoke test needs a release build and, the first time, a browser:

```bash
npx playwright install chromium
npm run release
npm run smoke
```

CI runs all four on every push and pull request.

## Finding your way around

- [How the code is laid out](docs/code_layout.md)
- [The PPU plan](docs/ppu_plan.md), step by step
- [An enhanced mode](docs/enhanced_mode.md), an idea for later
- [Annotating ROMs](docs/rom_annotation.md) with methods from genomics
- [TODO.md](TODO.md): what's done, and ideas for what's next

Many of the sample games are written in Clojure with the [NES game development toolkit](https://github.com/dfornika/nes-gamedev-toolkit-clj), and come here as finished ROMs.

## Credits

- [jsnes](https://github.com/bfirsh/jsnes), by Ben Firshman and contributors
- Concentration Room, Thwaite and the 240p Test Suite, by Damian Yerrick (the last after Artemio Urbina), under the GPL. Details are beside each one in [`resources/public/roms`](resources/public/roms)
- Alienscape's art, by Hexany Ives (CC0)
- The test ROMs, by Shay Green, Kevin Horton and Joel Yliluoma: see [`test-roms`](test-roms/README.md)
- The [NESdev Wiki](https://www.nesdev.org/wiki/Nesdev_Wiki), the reference for how the hardware works
