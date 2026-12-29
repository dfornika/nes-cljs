# TODO

Ideas for where to take NES.cljs next, roughly grouped. Nothing here is
committed to; pick whatever looks fun.

## Done so far

- [x] **Phase 0** – load and run ROMs (jsnes via interop), canvas screen, keyboard input
- [x] **Phase 1** – inspectors: cartridge header, CHR tile viewer, CPU registers and
  disassembly, memory watch; pause / step instruction / step frame
- [x] **Phase 2** – system schematic lit by live bus traffic, bus log of I/O register
  accesses, per-step bus accesses; sprite (OAM) viewer; Power Data Box
- [x] **REPL tools** – `nes.repl` (rd / poke! / regs / step! / frame! / press! / dis /
  hexdump), immutable snapshots with diff and search, datafy/nav, declarative lenses,
  a first lens for Concentration Room
- [x] **More views** – Lens tab (live lens fields), Background (nametables + scroll),
  Palettes; Portal in dev builds

## Seeing more of the hardware

- [ ] **Schematic follow-ups** – filter the bus log (PPU / APU / controllers / mapper);
  click a log line to jump to that register; show the mapper's current banks on the chip;
  draw the CIRAM A10 (mirroring) wire from the cartridge to video RAM
- [x] **Schematic: don't slow the game** – live traffic is now a switch, off at first
  and remembered (an older phone found the game unplayable with it on); the bus
  watching is cheaper (numbered counters; RAM and ROM watched one frame in four and
  scaled up). On a 4x-slowed browser: off 35 fps, same as other tabs; on 25 (was 18)
- [x] **Schematic on our console** – `nes.traffic` counts every access, for about 0.5 ms a
  frame, and nothing when it's off. Most of the live view's cost was drawing it: the wires'
  dashes now move with each sample, not 60 times a second, and the log is updated twice a
  second (2026-12-25)
- [ ] **Sprite viewer follow-ups** – show the 8-sprites-per-scanline limit and sprite 0
  hit; highlight sprites drawn behind the background
- [ ] **Background viewer follow-ups** – show mid-frame scroll changes (status bars) as
  separate bands; mark which nametables are mirror copies
- [x] **Register decoder** – PPUCTRL / PPUMASK / PPUSTATUS shown as named bits (PPU tab),
  with a diagram of where the PPU is in the frame
- [x] **Partial frames while stepping** – show the picture as far as the PPU has drawn
  it, with a marker at the current scanline and dot; **Step line** button, `(line!)`
- [x] **PPU internals: v, t, x and w** – the scroll registers in the PPU tab, bit by bit
  (`emu/ppu-scroll`, decoded with `nes.ppu.registers`)
- [ ] **A log of PPU register writes** with the scanline and dot they happened on (see
  `docs/ppu_plan.md`, step 8: easier with our own PPU)
- [ ] **Mapper / bank view** – which PRG and CHR banks are switched in right now

## REPL-driven development

- [x] **Match lenses by ROM hash** (SHA-1 without the header, as No-Intro lists it)
- [x] **Several lenses per game**, plus lenses for any game; picker in the Lens tab;
  `lens!` / `lenses` / `look` / `lens-source` at the REPL, Copy as EDN in the tab
- [x] **Lenses as data files** – the bundled ones are `resources/nes/lenses/*.edn`, with no code in them, and
  a malli schema says what a file may have in it (`nes.inspect.lens-schema`, 2026-12-28)
- [x] **Open a lens file in the page** – checked against the schema first, so it can be anyone's; kept in the
  browser; used in place of a built-in lens of the same name (`nes.app.lens-files`). The guide to writing them is
  `resources/public/lenses.html`, and the tests check its examples (2026-12-28)
- [ ] **Search the memory in the page** – "find the bytes that just went down", as `search` and `diff` do at the
  REPL, for finding a lens's addresses without one
- [ ] **Lens fields with notes** (e.g. "approximate") and units, shown in the Lens tab
- [x] **Edit a lens value from the Lens tab** (RAM, or ROM: a live ROM hack; download the
  changed ROM from the Cartridge tab)
- [ ] **Freeze a lens value** (write it every frame, like a Game Genie code)
- [ ] **Lenses for the other sample ROMs** (Thwaite, 240p Test Suite)
- [x] **Mega Man 2 lenses** from Data Crystal's RAM map, checked against the game
- [x] **Legend of Zelda lenses** – Link, inventory, screen/enemies, save files; ROM: weapon
  power, shops, world, cave and ending text (editable)
- [x] **Super Mario Bros., Super Mario Bros. 3, Metroid and Castlevania lenses** (2026-12-24) – RAM only, from Data
  Crystal's maps and public disassemblies. Not checked in the running games yet
- [x] **Super Mario Bros. 2, Final Fantasy, Punch-Out!!, Mega Man 3, Ninja Gaiden I and II, and Batman lenses**
  (2026-12-25) – the same way. Punch-Out!!'s has been checked in the running game (2026-12-29); the others
  not yet. Batman's has no disassembly behind it
- [x] **Other versions of a game** – extra bytes at the end of a file don't stop it being recognised, and
  the Lens tab can use a known game's lenses for a file it doesn't know (2026-12-25)
- [x] **ROM lenses** – `[:rom spec]` reads the cartridge by file offset; Mega Man 2's boss
  weaknesses, game rules and credits
- [x] **Text tables** – .tbl files; `:text` / `:screen-text` lens fields; Screen as text in the
  Background tab (load any .tbl)
- [ ] **Patch files** – save ROM changes as an IPS patch instead of a whole ROM
- [x] **CHR ROM editing** – the Tiles tab's editor and `emu/tile-poke!` (ROM lenses still only
  change PRG ROM)
- [ ] **Snapshot history** – keep the last few seconds of per-frame states (see Rewind); ask
  "when did $0075 last change?"
- [x] **Restore a snapshot** – save states instead, which hold everything: `(save)`, `(restore! s)`
  and `(what-if 60 :right)` at the REPL (`nes.save-state`, 2026-12-26). A snapshot is still for reading
- [ ] **Finish the croom lens** – which card the pointer actually selects; whether
  poking tries-left shows on screen after the next miss

## Debugging tools

- [x] **Overlays** – `nes.inspect.overlay`: shapes (boxes, lines, circles, text) drawn over the game's
  picture from lens values, as data; checkboxes under the screen; `(overlay! name fields draw)`
  at the REPL. "Sprites" boxes every sprite in any game; a game built here can bring its own
  (Catch the Stars shows the squares it compares to decide what's touching)
- [x] **Performance readout** – fps, time per frame, load, display rate and which emulator, over the screen's
  corner (`nes.ui.performance`, 2026-12-28)
- [ ] **Overlay follow-ups** – overlays for the lenses we have (Mega Man 2 and Zelda keep
  positions in known places); the 8-sprites-per-line limit and sprite 0 hit as overlays; a
  trail of where something has been; click a shape to open its lens field or set a breakpoint
- [ ] **A way out to the host** – let a game call ClojureScript while it runs, for logging,
  assertions in tests, and trying out logic before writing it in 6502. Two ways, both worth having:
  (1) a debug port: a write to an unused address ($4018-$401F do nothing on a real NES), which
  the emulator notices. The ROM still runs anywhere else, the hook just doesn't fire.
  (2) a host-call opcode: one of the 12 that jam a real 6502 ($02, $12, $22...), followed by a
  byte saying which function. The emulator runs the function and carries on. More powerful
  (it can stand in for a whole routine) but the ROM only runs here, so builds must be able to
  refuse or strip it. Start with (1) in `nes.cpu.harness`, where it's a few lines. (Both
  belong with the enhanced mode: `docs/enhanced_mode.md`)

- [x] **Breakpoints** – execute / read / write / access, address ranges, a value to match,
  conditions from the REPL; gutter dots in the CPU tab, "on write" buttons in the Memory
  and Lens tabs; `break!` / `breaks` / `unbreak!` / `why` / `continue!`
- [ ] **Breakpoint follow-ups** – remember them per ROM; stop on NMI / IRQ; stop on a PPU
  register write at a given scanline; log instead of stopping (tracepoints)
- [x] **CPU tab: column headings** (with tooltips), **the last 3 instructions stepped through**
  stay above the highlighted one, and the stack shows where SP points and how full it is
- [ ] **Know what each stack byte is** – track JSR / PHA / PHP / interrupts as they push, so the
  stack view can say "A, saved by PHA at $C135" or "interrupted at $C12E" instead of guessing
- [ ] **A longer history** – the last few instructions before a breakpoint or pause too (needs
  the emulator to keep a short trace while running)
- [ ] **Step over / step out / run to line** in the disassembly
- [x] **Symbolic disassembly** – `STA PPUCTRL` instead of `STA $2000` for every game (hover
  for the number); games built here also show their own variables and labels
- [ ] **Name addresses yourself** – in any game, from the page or the REPL; kept per ROM
- [ ] **Trace log** – record every instruction for N frames; search and diff it
- [ ] **Memory editing and freezing** – poke values, lock a byte (like a Game Genie)
- [x] **Save states** – `nes.save-state`: save, restore and fork our whole console (not jsnes).
  One state is 13-21 KB, and each shares what hasn't changed with the one before. A state for every
  frame (`npm run bench:saves`): under 0.1 ms each, and a minute of them 12-30 MB, for Super Mario
  Bros. 1 and 3, Zelda, Metroid and Kirby's Adventure
- [x] **Rewind** – hold R, ◀◀ Rewind or L2 to go back, up to a minute, and let go to play on from there;
  F, ▶▶ or R2 comes forward again through the frames played, while rewinding or paused; otherwise it's
  fast-forward.
  Analog triggers set the speed by how far they're pressed: 0.25x to 8x (`nes.app.rewind`,
  `nes.app.shuttle`, 2026-12-26)
- [ ] **Rewind follow-ups** – sound, played backwards; a timeline to drag; a gamepad with a different layout;
  the toolkit's hot-swap should call `rewind/clear!` (or `jumped!`), as the variables may have moved
- [x] **Things that don't rewind** – as in *Braid*: tap an enemy, and it stays as it is now
  when the rest goes back (`nes.app.rewind.immune`). A lens says where a game keeps its objects, as data (`:objects`,
  see `nes.inspect.objects`): Super Mario Bros. 1, 2 and 3 so far. Or "Only
  rewind me": everything's immune but what you tap. In a
  running game they carry on in the present, as Braid's do (2026-12-27)
- [ ] **Things that don't rewind: follow-ups** – objects in other games' lenses (Zelda has slots
  too); what they make meanwhile (Birdo's eggs) isn't kept; the player as one; coins and blocks, which are background
- [ ] **Twists from a file** – a lens file (they can be opened now) could also say what's
  immune from the start, so a "twist" on a game can be shared
- [ ] **Edit the past** (with the toolkit's hot-swap) – change a game's code, replay the last few
  seconds of buttons with it, and see the old path beside the new
- [ ] **Splice one game into another** – Mega Man moving like Mario, SMB2's cast in SMB3, bouncing
  fireballs for Mega Man, Link in SMB, an eight-way whip for Simon Belmont. Two ways:
  - *puppeteer* (try this first): a second, hidden console runs the other game with the same buttons, and
    every frame its values (Mario's speed) are copied into this one, by way of both games' lenses. The hard
    part is telling the hidden game about walls and floors
  - *splice*: move the routine into the ROM, on this game's variables, using the code log and the
    disassemblies to find it and somewhere to put it; share it as an IPS patch, never a ROM
- [ ] **Persist the watch list** per ROM in localStorage

## Code lenses: finding and naming subroutines

Lenses for code: name a game's subroutines, and find them automatically.
In an experiment (scripts in the conversation, not committed), following
code statically from the interrupt vectors found 17 subroutines in
Concentration Room and 7 in Mega Man 2's fixed bank. A minute of play,
recording what ran, found 40 and 97. Jump tables, data after `JSR`, and
bank switching defeat static analysis; recording only sees what was
played. So combine them.

- [x] **Code/data logger** – the Code tab (and `record-code!` / `code-summary` at the REPL):
  code vs data per PRG ROM byte, instruction starts, `JSR` targets with call counts, jump-table
  targets, NMI vs main loop; a map of the ROM; download as a table of our own, or as FCEUX's or Mesen's .cdl
  (`nes.code-log-files`)
- [ ] **Code/data logger follow-ups** – remember logs per ROM (they're lost on reload); CHR ROM
  (which tiles get drawn); IRQ handlers marked as such; check the .cdl files in FCEUX and
  Mesen themselves.
  (Indirect data reads and sound samples are recorded on our own console, 2026-12-25. The jsnes
  recorder took dummy reads after branches and RTS for instructions until then, so call counts
  and .cdl files from before are too generous)
- [ ] **Routine discovery** – a pure function: logged entry points plus static traversal from
  them (and from the vectors) into a list of routines with their extent, calls and callers
- [ ] **Routine metadata** – RAM read and written (static and observed); hardware touched,
  as tags (PPU, controller, sound, bank switching); runs from the main loop or NMI
- [ ] **Code tab** – the routines, with calls and CPU cycles per frame (a profiler); click
  one to see it disassembled
- [ ] **Code lenses** – `{:rom sha1 :name "play sound" :at 0x3C061 :doc ...}`, registered like
  lenses (by ROM file offset, so banks don't matter), shown in the disassembly and usable
  for breakpoints by name
- [ ] **Call stack** while paused, from tracking `JSR`/`RTS` (the push-an-address-and-`RTS`
  trick will occasionally confuse it)
- [ ] **"Written by" on lens fields** – which routine changed this value (e.g. Mega Man's
  HP), from watching writes and mapping the instruction to its routine
- [ ] **Import/export labels** – FCEUX and Mesen label files; names (not code) from public
  disassemblies (Zelda 1 by Aldo Nunez, Super Mario Bros.) and Data Crystal's ROM maps
- [ ] **Recognizing routines by their behavior** – suggest names: writes `$4016` then reads it
  8 times → reads the controller; writes `$2007` in a loop → copies to video memory
- [ ] **Our own games' compiler** emits code lenses, so the same tools debug them
- [ ] **Annotation by homology** – the gene annotation idea: recognize a routine because it
  resembles one already named in another game (shared sound drivers, libraries), by comparing
  instruction sequences with the operands masked out, the way BLAST transfers gene names.
  Notes, with genome formats for all of it (FASTA, GFF3, GenBank, alignments, Mash), in
  `docs/rom_annotation.md`
- [ ] **A GFF3 file from every build** (and a Mesen `.mlb`): where each subroutine and table
  is, from the linker. The true answer to test homology search against; see
  `docs/rom_annotation.md`, "Where to start"

## Playing games properly

- [x] **Sound** – Web Audio (AudioWorklet), volume, remembered on/off
- [x] **Gamepad support** and **player 2** (keyboard and second gamepad)
- [x] **Speed control** – 0.25× to 4× (sound muted away from 1×)
- [ ] **Remappable keys** and gamepad buttons
- [ ] **Sound at other speeds** – resample instead of muting
- [ ] **Turbo key** – hold to fast-forward
- [x] **Touch controller** – D-pad, A/B, Select/Start for phones and tablets: under the screen in
  portrait, beside it in big screen landscape; multi-touch, sliding, diagonals
- [x] **Page fits the window** (no page scroll), **big-screen mode** with a pull-up
  inspector drawer, **full screen**, Sample ROMs and Controls in pop-ups
- [x] **More sample ROMs** – Thwaite, 240p Test Suite
- [x] **Zipped ROMs** – .zip (pick between several ROMs in one) and .gz
- [ ] **Keyboard shortcuts** for big screen / full screen / pause
- [x] **A divider between the screen and the inspectors** – drag it sideways (or arrow keys);
  double-click to reset; remembered between visits. With room, the CPU tab's stack sits
  beside the instructions
- [ ] **Remember the rest of the layout** (big screen, drawer height, tab) between visits

## Our own emulator core (Phase 3)

- [x] **6502 CPU in ClojureScript** – `nes.cpu.core`: the 151 official instructions, with
  cycle counts and jsnes's exact bus accesses; swappable for jsnes's CPU inside the jsnes
  emulator (CPU tab, `emu/use-cpu!`). jsnes still takes interrupts and unofficial opcodes
- [x] **Validate against `nestest.nes`** – every line of its log matches (registers, flags,
  cycles), official and unofficial instructions
- [x] **Side-by-side check** – the CPU tab's Compare runs both CPUs for 600 frames and checks
  picture and RAM every frame: identical on all the games tried
- [x] **nestest in CI** – vendored in `test-roms/nestest`, as nescore does
- [x] **Interrupts in ClojureScript** – NMI, IRQ and RESET in `nes.cpu.core`, following jsnes's
  timing rules; jsnes now runs nothing but the 12 opcodes that jam the CPU
- [x] **Unofficial opcodes** – all 93, in the opcode table (`*` in the disassembly), the
  Instructions tab and `nes.cpu.core`; nestest's whole log (8,991 lines) matches
- [x] **Faster core**
  - [x] 2026-12-13: numeric `==` instead of `=`/`contains?` on its paths: nestest 2.4 → 1.3 ms
    (`npm run bench:cpu`), jsnes with our CPU 194 → about 230 fps
  - [x] 2026-12-25: no closures or volatiles made per instruction, and the instruction picked by
    number (`nes.cpu.mnemonics`), not by comparing names: 10-15% off a whole frame
- [ ] **A ClojureScript PPU**, then a whole console behind the `Emulator` protocol. A plan,
  step by step, in `docs/ppu_plan.md`: portable `.cljc`, by the dot, with a whole-frame
  renderer as its test oracle; first milestone, our own games running on our own console
  - [x] **Step 1: registers and scroll** – `nes.ppu.registers` (the eight registers, v/t/x/w)
    and `nes.ppu.memory` (where PPU addresses lead, mirroring). Checked against jsnes with
    random register accesses (`nes.ppu.jsnes-compare-test`), which found three places jsnes
    differs from the hardware: $2004/$2007 reads don't refresh its bus latch, it uses 15 bits
    of v as the address (not 14), and its palette doesn't repeat right at $3F20-$3FFF
  - [x] **Step 2: a whole-frame renderer** – `nes.ppu.render`: a frame of palette indexes from
    memory, OAM and registers, walking v with step 1's increments. Its pictures of all five of
    our games match jsnes's pixel for pixel (`nes.ppu.render-jsnes-test`), apart from two
    places jsnes differs from a PPU: it blacks out the left 8 pixels when either layer is
    hidden there, and it draws 32 tiles a line, so with fine X scroll the last few pixels on
    the right are backdrop (a PPU draws a 33rd tile)
  - [x] **Step 3: the dot-stepped PPU** – `nes.ppu.core`: `tick!` runs one dot (fetches,
    shift registers, scroll increments, sprite search and fetches, the pixel, vertical blank,
    the odd frame's skipped dot), and `cpu-read!`/`cpu-write!` for the registers that act
    differently while drawing. Random frames match `nes.ppu.render` pixel for pixel, with the
    same sprite 0 hit and overflow; a scroll split works; our games' frames from jsnes's state
    match too. Not yet: the overflow flag's hardware bug, the PPUSTATUS-read race at the start
    of vertical blank, speed (about 38 ms a frame on the JVM; 16.7 is the budget)
  - [x] **Step 4: a console and mapper 0** – `nes.machine` (our CPU and PPU, RAM, controllers,
    sprite DMA, NMI) with `nes.cartridge` (mapper 0), and `nes.emulator.machine` for the app:
    the CPU tab's "Run the game on: NES.cljs's own console". Our five games run on it in lockstep
    with jsnes, same RAM and picture every frame (`nes.machine-test`). It starts, ends frames and
    takes NMIs by jsnes's rules, so the two can be compared cycle for cycle. About 27 frames a
    second in the browser at first; 60 since 2026-12-13 (see "Speed" below). Two more jsnes differences found on the way: it never skips
    the odd frame's dot, and its $3000-$3EFF ignores the cartridge's mirroring
  - [ ] **Step 4 follow-ups** – our games' headless tests (`nes.cpu.harness`) on the real console,
    so their NMI budgets are measured rather than estimated
  - [x] **Step 5: compare with jsnes in the app** – the CPU tab's "Check against jsnes as you
    play": jsnes runs beside our console with the same buttons, RAM and pictures are compared
    every frame (`nes.inspect.compare`), and the game pauses at the first difference with both pictures,
    a diff and the RAM that differs. `nes.machine-test` now uses the same rules, from power on
    (ours starts with jsnes's RAM). One more jsnes difference: lines drawn with drawing off show
    the backdrop as it was when the frame began
  - [x] **Step 6: test ROMs** – blargg's PPU tests for mapper 0 in `test-roms/` (with a
    README and scoreboard), run by `npm run test:roms` (`nes.rom-suite`, in CI). 40 of 41 pass
    on our console (jsnes: 24). Fixed on the way: NMI cancelled by a $2002 read or NMI turned
    off one PPU clock after vertical blank starts, an NMI turned on just before it ends; the
    latch fading per bit; the sprite search's timing and its overflow bug
    (`nes.ppu.sprite-search`); blargg's power-on palette
  - [ ] **The odd frame's skipped dot vs. PPUMASK** – `ppu_vbl_nmi/10-even_odd_timing` (#3):
    turning drawing on and off take effect after different delays on a real PPU
  - [ ] **More test ROMs** – AccuracyCoin; the CPU's DMA tests
  - [x] **Sprite DMA reads through the bus** (2026-12-13) – `nes.machine/dma-cycle!` spreads
    the copy over its 513 or 514 cycles: a wait, then a read through the bus and a write to
    sprite memory per byte, so the PPU moves on between reads and DMA from $2000-$3FFF reads
    the PPU's registers. `ppu_read_buffer` passes. (The write goes straight into sprite memory
    rather than through $2004's drawing-time behaviour.)
  - [ ] **Step 7: more mappers** – see the plan
    - [x] **Mapper 2 (UxROM)** – `nes.cartridge/Uxrom`; the 240p Test Suite runs on our
      console with the same RAM as jsnes every frame (`nes.machine-test`)
    - [ ] **Who's right about the 240p Test Suite's picture?** Two differences from jsnes,
      left out of `nes.machine-test`: jsnes leaves line 0 black (ours draws it like line 1),
      and draws the title screen's character (8x16 sprites from tile RAM) scrambled, where
      ours looks clean. Probably jsnes in both cases, but check against hardware behaviour
      (or Mesen) before calling it, and add them to `nes.inspect.compare` if so
    - [x] **Mapper 3 (CNROM)** – `nes.cartridge/Cnrom`: switchable tiles. No CNROM game
      among the samples, so `nes.machine-test` assembles a small one (with zeropage.asm)
      and compares it with jsnes through all four tile banks
    - [x] **Mapper 1 (MMC1)** – `nes.cartridge/Mmc1`: program and tile banks, and mirroring
      set by the game. Follows the hardware where jsnes doesn't (mirroring 1, the 32 KB
      mode's bank number; listed in its comments). `nes.machine-test` assembles a program
      that uses every register and compares it with jsnes
      - [ ] The chip ignores a write on the cycle right after another one (an INC on
        $8000-$FFFF); neither we nor jsnes do that, as the cartridge doesn't see CPU cycles
      - [ ] Bit 4 of the program bank turning the RAM at $6000 off (jsnes leaves it out too)
      - [x] blargg's all-in-one test ROMs (MMC1) are in `test-roms/` (2026-11-27):
        `instr_test-v5/all_instrs` passes, and `ppu_vbl_nmi` fails only where its single
        ROM does. Not yet tried on a real MMC1 game
    - [x] **Mapper 4 (MMC3)** (2026-12-13) – `nes.cartridge/Mmc3`: 8 KB program banks, 1 and
      2 KB tile banks, mirroring, and the line counter. It counts rises of the PPU's address
      line A12 (`nes.ppu.memory/AddressBus`, timed with `nes.ppu.core/clock`), and
      `nes.machine` takes its IRQs. blargg's `mmc3_test_2` passes but for `6-MMC3_alt`
      (the chip's other revision); `nes.machine-test` compares banks and mirroring with
      jsnes. The PPU's sprite fetches now happen on dot 5 of each 8 (261 ...), and the
      background's first pattern byte on dot 5 too, as on hardware, so A12 rises on time
      - [ ] Not yet tried on a real MMC3 game; jsnes's MMC3 interrupts come on other lines
        (it counts at the end of each line), so "Check against jsnes" will flag status bars
      - [ ] $A001 (turning the RAM at $6000 off, or read-only) is ignored, as in jsnes
    - [x] **Mapper 7 (AxROM)** (2026-12-27) – `nes.cartridge/Axrom`: 32 KB program banks and one
      screen of background or the other (Battletoads, Marble Madness, Cobra Triangle).
      `nes.machine-test` assembles a program that uses both and compares it with jsnes
    - [x] **Headers signed "DiskDude!"** (2026-12-27) – an old ROM tool's signature in the
      header's unused bytes turned mapper 1 into 65; `nes.rom/parse-header` ignores it
    - [x] **Mapper 66 (GxROM)** (2026-12-29) – `nes.cartridge/Gxrom`: 32 KB program banks and
      8 KB tile banks, picked together (Super Mario Bros. / Duck Hunt). `nes.machine-test`
      assembles a program that uses both and compares it with jsnes
      - [ ] Not yet tried on a real GxROM game
    - [x] **Mapper 9 (MMC2)** (2026-12-29) – `nes.cartridge/Mmc2`: 8 KB program banks, and 4 KB
      tile banks that switch partway along a line as the PPU fetches tiles $FD and $FE
      (Punch-Out!!). The page's views read tiles with `nes.ppu.memory/look`, so they don't
      set it off. `nes.machine-test` assembles a program that switches twice in every line and
      compares it with jsnes
      - [x] Tried on Punch-Out!! itself: it plays at 60 fps on our console (2026-12-29)
      - [ ] The views' reads do go through the MMC3's line counter (`address!`): give it a
        `video-peek` too
    - [ ] Next, the simplest first: 11 (Color Dreams), 10 (MMC4: the MMC2's near twin), 5 (MMC5:
      Castlevania III, a big one)
  - [x] **Sound: the APU** (2026-12-24) – `nes.apu.core` and `nes.apu.channels`, `.cljc`, a
    CPU cycle at a time: two pulses, triangle, noise, the sample channel (its DMA holds the
    CPU, and takes turns with sprite DMA, in `nes.machine/dma-cycle!`), the frame counter and
    both interrupts. All 30 of the sound chip's test ROMs in `test-roms/` pass
    - [ ] **An NMI that takes over a BRK or an IRQ** (`cpu_interrupts_v2`'s tests 2 and 3):
      the CPU should pick which handler to go to late in the sequence, not at its start
    - [x] **A Sound tab** – each channel's note, volume and waveform as the game plays, with
      switches to mute it or hear it alone (`nes.ui.sound`)
      - [ ] The last few seconds as a scrolling piano roll; the same for jsnes's sound chip
    - [ ] The TV's own filters (the NES cuts below 90 and 440 Hz and above 14 kHz; the page
      only cuts below about 40)
    - [ ] The bus monitor for our console (step 4's follow-ups) would light up the schematic's APU
  - [ ] **Background and Sprites tabs from `nes.ppu.render`** – instead of each decoding
    memory itself (the plan's step 2 suggested it; not done yet)
- [x] **Speed: our console at full speed** (2026-12-13) – 24.5 → about 103 frames a second
  in `npm run bench:cpu` (Star Run, 300 frames), and 60 (the display's rate) in the page. From
  a profile: the records' fields read directly (`(.-core ppu)`, `(.-ppu m)`), not by keyword;
  NMI checked when vertical blank starts or ends, not every dot; no `let` in expression
  position on the per-dot and per-instruction paths (ClojureScript wraps those in a function);
  numeric `==`. The sound chip (2026-12-24) took it from about 105 to 95. jsnes alone is still about 2.5× faster. Next, if needed: `tick!` and
  `background-dot!` themselves (now most of the time), the CPU's closures
- [x] **Speed: the PPU runs late** (2026-12-24) – the console lets the PPU fall behind and
  catch up a tile or a line at a time, just before anything could notice (`nes.machine`,
  `nes.ppu.core/run-dots!`). About 10 → 5 ms a frame, with every frame's state unchanged
- [x] **Speed: another third** (2026-12-25) – about 5.0 → 3.2 ms a frame (Star Run), 6.4 → 3.9
  (Concentration Room), with every frame, sound sample and register unchanged. The CPU (see
  "Faster core"); the sound chip mixes only when a level changes; `find-sprites!` makes no
  garbage; nametable starts worked out once; sprites looked for only near a tile that has one.
  In Chromium slowed 4x, 59 screen refreshes a second (was 11)
  - [ ] What's left is spread thin. The live Schematic still slows a 4x-slowed browser a lot
- [x] **Our console is the default** (2026-12-24). jsnes runs cartridges ours can't (see
  `nes.cartridge/mappers`), and is offered when a device can't keep up (`nes.app.pace`). In Chromium slowed 4x, ours gets
  about 40 fps and jsnes 60
  - [x] So that jsnes isn't needed for them: our console's own bus monitor (the Schematic's live
    traffic) and code/data log (the Code tab, `nes.code-recorder`), both 2026-12-25. Every tab works
    on our console now; jsnes is for other mappers, slow devices, and comparing with
- [ ] **An enhanced mode** – after our own PPU: options for any ROM (no sprite limit,
  overclocking without changing what's on screen, other master palettes), then a "meta-NES
  mapper" (per-tile palettes, a multiplier, more sprites, extra sound), and perhaps one day a
  different machine (16:9, more colors, extended opcodes). See `docs/enhanced_mode.md`

## Making games (Phases 4 and 5)

**Moved out (2026-11-25).** The game-making code and the games now live in
their own repository, <https://github.com/dfornika/nes-gamedev-toolkit-clj>.
`gamedev-toolkit` became two libraries there: `zeropage` (the assembler,
generators, subroutines, analysis) and `cartridj` (ROMs, tiles, palettes,
the runtime and engine pieces). nes-cljs depends on neither. It plays the
games as prebuilt `.nes` files with a names file beside each one
(`resources/public/roms/cartridj`, read by `nes.inspect.debug-info`). The toolkit
side depends on nes-cljs: its REPL workbench uses nes-cljs's console, and
its CPU tests use `nes.cpu.core`. The list below is kept as history; new
toolkit work is tracked in that repo. The opcode table and disassembler
are zeropage's now (`zeropage.opcodes`, `zeropage.disasm`). The CPU stays
here: `nes.cpu.core` is an emulator's CPU (dummy reads, DMC quirks), and
zeropage has its own simple one for running code under test. The two
share an interface (`zeropage.cpu/Cpu`; ours is adapted in
`nes.cpu.zeropage`), and `nes.cpu.zeropage-test` runs random programs on
both to check they agree. See `libs/zeropage/docs/cpu-interface.md` in the
toolkit repo.

The plan is in `docs/clojurescript_game_dev_notes.md`.

- [x] **Assembler** – `gamedev-toolkit.asm`: 6502 assembly as Clojure data
  (`[:lda [:imm 1]]`, `[:sta :player-x]`, `[:lda :table :x]`), labels, expressions,
  `:db` / `:dw` / `:org`, a listing; errors that name the form
- [x] **ROM builder** – `gamedev-toolkit.rom`: PRG + CHR + iNES header into a `.nes`
  file (NROM), loaded straight into the emulator with `(play! ...)`
- [x] **Tiles as text** – `gamedev-toolkit.chr`: draw tiles as strings of `. 1 2 3`
- [x] **Hello world** – `games.hello`: a face to move around, built entirely from
  ClojureScript; in the Sample ROMs menu, assembled in the page
- [x] **Run routines without a console** – `nes.cpu.harness/run-routine`: assembled code
  on the ClojureScript CPU in `npm test`, with cycle counts
- [x] **Memory and symbols** – `gamedev-toolkit.memory/allocate`: declare variables as data
  (`:u8`, `:u16`, enums, bits, arrays, structs, structures of arrays) and it places them, zero
  page first. A built game brings a "Variables" lens and its names (`nes.inspect.debug-info`,
  `nes.workbench`): `STA player.x` and `main:` in the CPU tab, breakpoints by name,
  `(rd :player/x)` `(break! :main)` `(dis :nmi)` `(syms)` at the REPL
- [ ] **Memory follow-ups** – put the most-used variables in the zero page
  (count uses in the code); show `:doc` in the Lens tab; a memory map of what's allocated
- [x] **Generators** – `gamedev-toolkit.gen`: `add16` `sub16` `inc16` `compare16` `move`
  `fill` `copy`; `when-flag` `if-flag` `do-while` `times` `forever`; `preserving`. Checked with
  test.check: the generated code runs on the CPU and is compared with Clojure arithmetic
- [x] **What code clobbers, worked out from the code** – `gamedev-toolkit.analysis/clobbers`
  reads the instructions (and follows calls); `times` refuses a body that changes its counter
- [x] **Subroutines** – `gamedev-toolkit.sub`: `sub`, `call`, `inline`; `link` includes only the
  ones reached; their descriptions show as tooltips on labels in the CPU tab
- [x] **More generators** – `multiply`, `divide`, `multiply-a` / `divide-a` (by constants, with
  shifts); `compare-signed`, `compare16-signed`, `add-signed-byte`; 8.8 fixed point (`:u8.8` /
  `:s8.8` variables, shown and edited as decimals in the Lens tab; `gen/fixed`, `gen/whole`);
  `fill` / `copy` up to 4 KB and `times` up to 65536; loops and conditions switch to a `JMP`
  by themselves when the body is too big for a branch; `analysis/size` counts bytes
- [x] **Tail calls** – a subroutine that ends by calling another jumps to it instead (`JSR` +
  `RTS` becomes `JMP`): a byte smaller, 9 cycles quicker, and no stack used, so chains of them
  can be any length. Done by `sub/link`
- [ ] **Simple optimizations** – e.g. drop a `LDA x` straight after `STA x`
- [ ] **Cycle counts without running** – for straight-line code, from the opcode table (for
  now, `nes.cpu.harness/run-routine` runs the code and reports the cycles it took)
- [x] **Runtime** – `gamedev-toolkit.runtime/program`: a game is a finite state machine (states
  with `:enter`, `:update` and `:exit` actions; `transition` between them) and the runtime is
  the rest: reset, the NMI handler, the controller
  (`when-held`, `when-pressed`), sprites (`sprite`, `metasprite`, hidden when not drawn), a queue
  of background writes (`queue`), whole screens (`draw-screen`, `text`), `random`
- [x] **A font** – `gamedev-toolkit.font`: A-Z, 0-9 and some punctuation, as tiles
- [x] **A first game** – `games.catch`, Catch the Stars: title, playing and game over states,
  fixed-point movement, a bouncing enemy that speeds up, a score. In the Sample ROMs menu
- [x] **Games run without a console in tests** – `nes.cpu.harness/console`, `boot!`, `frame!`,
  `hold!`: play a game on the CPU alone, press buttons, check its variables and that each
  frame's work fits in a frame (and the NMI handler in vertical blank)
- [x] **Cartridges as EDN** – `gamedev-toolkit.rom-edn`: any ROM as a container (its bytes as
  hex), a game built here as its source (every instruction, tiles as drawings); both go back to
  the same `.nes` file. Save from the Cartridge tab, or `(save-edn!)`
- [x] **Download the built ROM** as a `.nes` file – Cartridge tab, or `(save! (catch/build))`
- [ ] **Runtime follow-ups** – check the queue for overflow; sound; a second controller;
  scrolling; more than 64 sprites' worth of flicker handling; pausing
- [ ] **EDN for ROMs not built here** – bytes the Code tab has seen run become instructions,
  the rest stay as `[:db ...]`: lossless always, more readable the more you play
- [ ] **Build from the command line** (the toolkit runs on JVM Clojure too): a `clj -X` entry
  that writes the `.nes` and `.edn` files
- [x] **Tile editor** – Tiles tab: click a tile and paint on it. The game's picture changes as
  you paint; the change goes into the cartridge's CHR ROM when the tiles can be traced back to
  it (so it's in the ROM and EDN you download), and the tile is shown as text to paste into a
  game's source. `(tile n)` and `(tile! n rows)` at the REPL
- [x] **Assets as data** – `gamedev-toolkit.tileset` (tiles by name instead of number),
  `gamedev-toolkit.palette` (colors and palettes by name), `gamedev-toolkit.screen` (a
  background drawn as text: 16 by 15 blocks with a legend, text over the top, packed as runs).
  The runtime takes `:screens` and draws one with `(background :title)`
- [ ] **Asset follow-ups** – read drawings and screens from `.edn` files; import a PNG as tiles;
  a screen editor in the page (paint with blocks, as the tile editor paints with pixels); share
  identical tiles; better packing for screens with patterns; levels bigger than a screen
- [ ] **Tile editor follow-ups** – undo; copy and paste tiles; flip and shift; paint with the
  palette the tile is drawn with on screen; games whose mappers switch 1 KB or 2 KB of tiles
  at a time (changes there stay in the PPU's memory only)
- [x] **The ladder** – `games.ladder`: five tiny programs, each a rung above the last, from
  `nil` (one instruction, 3 bytes: a valid cartridge that does nothing) through `color`,
  `pulse` (the smallest game loop), `pad` and `sprite`, each adding one idea and one piece of the
  toolkit. In the Sample ROMs menu; `(play! (ladder/build :nil))`
- [ ] **Ladder follow-ups** – a page that shows a rung's source beside it running; more rungs
  (a background, sound, scrolling); the same for the toolkit's layers (assembler → generators →
  subroutines → runtime)
- [x] **Engine, part one: a platform game on one screen** – `games.hopper`, Star Hopper, and
  what it needed:
  - **Solid blocks** – `:solid? true` on a metatile; each screen carries a map of them, and
    `rt/solid-at` / `rt/probe` ask "is the background solid at this pixel?"
  - **Platformer physics** – `gamedev-toolkit.platformer`: `move-body` (gravity, landing on
    things, bumping heads, walls) and `jump`, generated for a body's own variables
  - **Objects** – `gamedev-toolkit.objects`: a pool of slots (a structure of arrays; type 0 is
    free) with `spawn`, `each`, `by-type`, `remove-it`; a level's objects are drawn in its text
    with its blocks (`in-drawing`) and spawned from a table (`spawn-all`)
  - **Sound effects** – `gamedev-toolkit.sound`: an effect is four register writes, and the
    sound chip's own fade and pitch-bend do the rest
  - **Facing both ways, and walking** – `tileset/sprites-flipped`; two frames, chosen by the
    frame count
  - `gen/indexed` operands (an entry in a table, by X or Y), so the one-byte generators and
    `metasprite` work on objects in a pool
- [x] **Art from a pack** – `resources/assets/hexanys-alienscape` (Hexany's Alienscape, CC0);
  `gamedev-toolkit.png` (JVM) turns pictures into NES tiles: nearest NES colors, palettes that
  cover the tiles, one palette per 16x16 area (repainting the few pixels that don't fit),
  shared tiles, animation frames. `games.alienscape.import` writes the result as data
  (`games.alienscape.art`), so the game builds anywhere; a JVM test checks it's up to date
- [x] **One set of rules, two games** – `games.platform-kit`: Star Hopper's rules with the looks,
  level and numbers passed in. `games.hopper` and `games.alienscape` are each a page of data
- [x] `rt/animated` (frames that take turns), `screen/from-tiles` (a screen from imported tiles,
  with what's solid drawn separately), `palette/rgb` and `palette/nearest`
- [ ] **Art follow-ups** – the pack's other three rooms (needs scrolling or doors between
  screens), its animated tiles (the liquid, the doors: needs CHR RAM or bank switching), the
  leech; reading what's solid from the art (most solid blocks look alike); an "import a PNG"
  button in the page
- [x] **Engine, part two** – `games.tower`, Star Tower, and what it needed:
  - **Kinds of block** – `:kind :solid / :one-way / :ladder` on a metatile; a ladder's top is
    worked out when the ROM is built (`screen/kind-bytes`) and is both climbable and stood on;
    `rt/on-kinds` tests what `probe` found
  - **One-way platforms and ladders** in `gamedev-toolkit.platformer`: `move-body` lands on a
    one-way platform only from above; `ladders` climbs with Up and Down
  - **Feel** – `platformer/speed-up` and `slow-down` (acceleration and friction), `cut-jump`
    (let go of A to cut a jump short)
  - **Music** – `sound/song` (notes by name, in frames), played on the triangle channel by
    the runtime (`:songs`, `rt/play-song`, `rt/stop-music`)
  - **Enemies that fall** – a walker with `:falls? true` walks off edges and drops
  - **Flicker instead of vanishing** – `objects/each-rotating` draws objects in a different
    order each frame
  - `games.platform-kit` takes all of these as options; Star Hopper and Alienscape are unchanged
- [x] **Engine, part three: scrolling** – `games.star-run`, Star Run, and what it needed:
  - **Levels wider than the screen** – `screen/level`: 15 rows of text up to 240 blocks long;
    its tiles, palettes and what's solid worked out a column at a time when the ROM is built
  - **Drawing as the camera moves** – `rt/level` draws the 32 columns around the camera; the
    main loop prepares each column that comes into view and the NMI handler copies it in
    (vertical mirroring: two screens side by side, as a ring); `rt/follow` moves the camera
  - **16-bit positions** – `:u16.8` variables, `gen/whole16`, `gen/add-wide`; 16-bit object
    fields (`objects/field16`); `solid-at` looks up a level position; `rt/on-screen` turns a
    level position into a screen one; `gen/when-close` across 16 bits
  - **One way to write operands** – every generator takes addresses, `[:imm n]`, table entries
    (`gen/indexed`) and 16-bit pairs (`gen/pair`, `gen/wide`)
  - `probe` and `solid-at` no longer change X, so code looking at objects needn't keep
    reloading the object's slot; `rt/restart` re-enters the current state; `rt/sprite-text`
  - The kit runs every game on 16-bit positions; Star Hopper, Alienscape and Star Tower are
    unchanged, and their tests pass as they were
- [ ] **Engine, part four** – a second mapper (UxROM or MMC1), for games that outgrow 16 KB
  (Star Run uses 9 of its 16); platforms that move (and carry the player); objects that appear
  as the camera nears them, instead of all being active all the time; vertical scrolling
- [ ] **Toolkit ergonomics** (from a review after part three) – the layers below are sound
  (the assembler, linker, allocator and generators have property tests, and every game is played
  headlessly in `npm test`), but some things are still kept by convention:
  - the runtime's scratch bytes (`:rt/temp`, `:rt/temp2`, `:rt/old`, `:rt/pointer`) belong to
    whichever routine is running: nothing checks two don't overlap. Declare them per routine,
    and have the linker check
  - which registers a routine changes is checked only by `gen/times`. `analysis/clobbers` could
    check `objects/each` bodies, and calls generally
  - a struct's fields are `:player/x` in code but `:player.x` in an overlay's values (when the
    lens flattens a struct of more than four fields); one spelling would be better
  - `games.platform-kit` is game code that's grown options; if a third kind of game wants it,
    split it into pieces instead of adding more
- [ ] **Engine follow-ups** – animation as data (frames and timings in a table) rather than
  code; a second voice for the music (on a pulse channel, giving way to sound effects);
  `move-body` for objects in a pool, so enemies can jump; the player climbing onto a ladder
  from beside it without lining up exactly
- [ ] **In-browser editor** – SCI (already a dependency) to write and run the
  assembler from the page
- [ ] **A small language** of expressions and typed variables that compiles to generators

## Ideas from SICP

Things that came up reading *Structure and Interpretation of Computer Programs* beside this
project. The rule for when one gets built: it helps make or debug the next thing on the engine
plan, or it's an afternoon. Otherwise it waits here.

- [ ] **A state as an address** – SICP's register machines keep 'where to go next' in a
  `continue` register. The 6502 version: a state is the address of its code, a transition
  stores a new address, and the dispatch is `JMP (state)`. It replaces the runtime's chain of
  compares. Worth doing when a game has more than a handful of states; the debugger can still
  show the state by name, from the symbol table
- [ ] **Scripts that pause** (coroutines) – the useful form of continuations on this machine.
  An object's behaviour written as a sequence ("walk left for 30 frames, wait, shoot, repeat"),
  with a `yield` that saves where to resume next frame in the object's slot. No heap: one
  address per object. Do it with object slots, in the engine work
- [ ] **Full continuations** (`call/cc`) would mean copying the stack. With 256 bytes of it
  and no heap, not on the 6502; the two items above get the useful parts
- [ ] **Calling conventions** – arguments here go in registers or variables, so there's
  nothing for a callee to clean up. It would matter with a software stack for arguments (as
  cc65 has), which costs enough cycles that games avoid it
- [x] **A pool of objects** – what games use where other programs use a heap: a fixed number
  of slots (a structure of arrays). Spawn and despawn, no fragmentation: `gamedev-toolkit.objects`.
  (It looks for a free slot each time; a free list would be quicker with many slots)
- [ ] **A priority queue** – MagerValp's AsmHeap is this (a binary min-heap of bytes in 128
  bytes, push and pop), not a memory allocator. As a generator it could order sprites by
  depth, or schedule "do this in N frames"
- [ ] **Pairs and garbage collection** – SICP 5.3 builds lists from two arrays, `the-cars` and
  `the-cdrs`, and collects garbage by copying. That's `[:soa n {:car :u8 :cdr :u8}]` here. A
  list memory with a stop-and-copy collector you can watch in the Memory tab would be a fine
  thing to learn from, and no use at all to a game
- [ ] **An evaluator on the NES** – SICP 5.4's explicit-control evaluator, written with the
  toolkit: a tiny Lisp running on the 6502, with the debugger showing `exp`, `env`, `val`
  and `continue`. Needs the item above. The far end of this road
- [ ] **A small language that compiles to generators** (layer 7 in the notes) – SICP 5.5's
  compiler is the model: functions returning instruction sequences, combined with
  `preserving`, which `gamedev-toolkit.gen` already has

## Running outside the browser

Non-UI code is written as `.cljc` from here on (the toolkit and games already are), so that
a JVM emulator could reuse it one day.

- [x] **Portability, stage one** – `nes.util` (hex, reading numbers) and `nes.bytes` (byte and
  32-bit arrays that read the same in the browser and on the JVM, where bytes are signed); 21
  namespaces moved to `.cljc`: `emulator` (the protocols), `debug-info`, `memory-map`, `gamepad`,
  `registers`, `disasm`, `cpu.reference`, `lens` and the lenses, `text-table`, `breakpoints`,
  `nametable`, `snapshot`, `sprites`, `rom`, `chr`, `code-log`, `routines`, `sha1`. Their tests
  are `.cljc` too and run on the JVM as well (`npm run test:jvm`, and in CI)
- [ ] **More tests on the JVM** – the assembler's and games' tests moved to the toolkit repo
  (2026-11-25); what's left here that runs code on `nes.cpu.core` could now run on the JVM too
- [x] **A portable CPU core** (2026-11-26, #27-29) – `nes.cpu.core` is `.cljc`: a `Bus`
  protocol, registers in an Int32Array through the `reg`/`set-reg!` macros, and nestest
  passing on the JVM
- [ ] **`nes.app.zip`** – unzipping uses the browser's `DecompressionStream`; the JVM has `java.util.zip`
- [x] **Split `nes.app.console`** (2026-11-25, #26) into the jobs it was doing
- [ ] **Views: what to show, separately from how** – so another front end (HumbleUI?) can
  reuse the rows of the disassembly, the stack, the lens values, the schematic's layout
- [ ] A JVM emulator needs `nes.machine`, which is still `.cljs`. Our own PPU (`nes.ppu.*`),
  sound chip (`nes.apu.*`) and mappers 0-4, 7, 9 and 66 (`nes.cartridge`) are all `.cljc`

## Housekeeping

- [ ] **A frame-budget meter** in the CPU tab: how much of each frame the game used (see
  `docs/enhanced_mode.md`). Doesn't need our own PPU
- [ ] **The breakpoint form sometimes empties itself** – in the smoke test, about one run in
  ten, the address typed into the CPU tab's "Stop on" form is gone before Add is clicked (the
  test now fills it in again). Find out why: something re-creating the form, or the way
  Reagent handles typing into inputs
- [ ] **A name** – "meta-nes" (after the Super NES, and Lisp's metacircular evaluator) is the
  candidate. Renaming moves the site's address, so do it once, perhaps when the toolkit
  becomes its own library and needs a name too
- [ ] Performance check: how much does the bus monitor cost? Consider a Web Worker
  for emulation if the UI gets heavy
- [x] CI: unit tests, release build and a browser smoke test on every push and PR
- [x] A README with screenshots (2026-12-29)
