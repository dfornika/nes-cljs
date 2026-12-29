// Smoke test: serve the built site, open it in headless Chromium, play the
// sample ROMs, visit every inspector tab, and try big-screen mode, failing
// on any page error.
//
//   npm run release && npm run smoke
//
// Options (environment variables):
//   SITE_DIR      directory to serve (default: resources/public)
//   CHROMIUM_PATH use this Chromium instead of Playwright's own
//                 (which `npx playwright install chromium` downloads)

import http from 'node:http';
import fs from 'node:fs';
import path from 'node:path';
import {chromium} from 'playwright';

const siteDir = path.resolve(process.env.SITE_DIR || 'resources/public');
const types = {'.edn': 'text/plain', '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css',
               '.nes': 'application/octet-stream', '.ico': 'image/x-icon', '.json': 'application/json'};

// A tiny static file server, so the test needs nothing else running.
const server = http.createServer((req, res) => {
  const urlPath = decodeURIComponent(new URL(req.url, 'http://x').pathname);
  let file = path.join(siteDir, urlPath);
  if (!file.startsWith(siteDir)) { res.writeHead(403).end(); return; }
  if (fs.existsSync(file) && fs.statSync(file).isDirectory()) file = path.join(file, 'index.html');
  fs.readFile(file, (err, data) => {
    if (err) { res.writeHead(404).end(); return; }
    res.writeHead(200, {'Content-Type': types[path.extname(file)] || 'application/octet-stream'}).end(data);
  });
});
await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
const url = `http://127.0.0.1:${server.address().port}/`;

const problems = [];
const check = (ok, message) => {
  console.log(`${ok ? 'ok  ' : 'FAIL'} ${message}`);
  if (!ok) problems.push(message);
};

// Where screenshots of failed steps go (CI uploads this folder on failure).
const shotDir = path.resolve(process.env.SMOKE_SHOTS || 'smoke-failures');

const browser = await chromium.launch(process.env.CHROMIUM_PATH ? {executablePath: process.env.CHROMIUM_PATH} : {});
try {
  const page = await browser.newPage({viewport: {width: 1400, height: 1000}});
  // Listen in on the sound: how loud the loudest sample sent to the
  // browser's audio thread (nes.app.audio) has been, and how many were sent.
  await page.addInitScript(() => {
    window.heard = {samples: 0, peak: 0};
    const post = MessagePort.prototype.postMessage;
    MessagePort.prototype.postMessage = function (message, ...rest) {
      if (message instanceof Float32Array) {
        window.heard.samples += message.length;
        for (const v of message) window.heard.peak = Math.max(window.heard.peak, Math.abs(v));
      }
      return post.call(this, message, ...rest);
    };
  });
  // Waits are for things to happen, so they can be generous: a slow
  // machine takes longer, a fast one doesn't wait.
  page.setDefaultTimeout(10000);
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  page.on('console', m => { if (m.type() === 'error') errors.push(m.text()); });

  // Run one step of the test. If it throws (say, something never
  // appeared), record which step and why, save a screenshot, and go on.
  const step = async (name, fn) => {
    try {
      await fn();
    } catch (e) {
      check(false, `${name}: ${e.message.split('\n')[0]}`);
      fs.mkdirSync(shotDir, {recursive: true});
      await page.screenshot({path: path.join(shotDir, name.replace(/\W+/g, '-') + '.png')}).catch(() => {});
    }
  };

  // Wait until `fn` (run in Node) returns something truthy.
  const until = async (fn, timeout = 10000) => {
    const end = Date.now() + timeout;
    for (;;) {
      const v = await fn().catch(() => null);
      if (v) return v;
      if (Date.now() > end) throw new Error('timed out waiting');
      await page.waitForTimeout(100);
    }
  };

  const colorsOnScreen = () => page.evaluate(() => {
    const c = document.querySelector('canvas');
    const d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data;
    const seen = new Set();
    for (let i = 0; i < d.length; i += 4) seen.add((d[i] << 16) | (d[i + 1] << 8) | d[i + 2]);
    return seen.size;
  });
  // The frame number, from the CPU tab
  const frame = async () => parseInt((await page.locator('text=/^Frame \\d+/').first().textContent()).match(/\d+/)[0]);

  await step('page loads', async () => {
    await page.goto(url);
    await page.waitForSelector('text=Samples');
    check(true, 'page loads');
  });

  await step('page fits the window', async () => {
    // The page itself shouldn't scroll (the inspector scrolls inside itself).
    const [scrollH, viewH] = await page.evaluate(() => [document.documentElement.scrollHeight, innerHeight]);
    check(scrollH <= viewH, `the page fits the window (${scrollH} <= ${viewH})`);
  });

  await step('divider', async () => {
    // Dragging the bar between the screen and the inspectors resizes
    // them; a double-click puts it back.
    const inspectorWidth = () => page.locator('.inspector').evaluate(e => e.getBoundingClientRect().width);
    const w0 = await inspectorWidth();
    const bar = await page.locator('.splitter').boundingBox();
    await page.mouse.move(bar.x + bar.width / 2, bar.y + bar.height / 2);
    await page.mouse.down();
    await page.mouse.move(bar.x + bar.width / 2 - 200, bar.y + bar.height / 2, {steps: 5});
    await page.mouse.up();
    const w1 = await until(async () => { const w = await inspectorWidth(); return w > w0 + 150 && w; });
    await page.locator('.splitter').dblclick();
    await until(async () => Math.abs(await inspectorWidth() - w0) < 2);
    check(true, `divider: dragging it resizes the inspectors (${Math.round(w0)}px → ${Math.round(w1)}px), double-click resets`);
  });

  // Each sample ROM should draw something: more than one color on screen.
  for (const [rom, file] of [['Hello', 'hello'], ['Thwaite', 'thwaite'], ['240p Test Suite', '240pee'],
                             ['Concentration Room', 'croom']]) {
    await step(`${rom} draws`, async () => {
      await page.click('button:text-is("Samples ▾")');
      await page.click(`button:text-is("${rom}")`);
      await page.waitForSelector(`.rom-name:has-text("${file}")`);
      const colors = await until(async () => { const n = await colorsOnScreen(); return n > 1 && n; });
      check(true, `${rom} draws to the screen (${colors} colors)`);
    });
    if (rom === 'Hello') await step('Hello responds to the controller', async () => {
      // The face is the only yellow on the canvas. Its left edge moves
      // right while Right is held.
      const faceLeft = () => page.evaluate(() => {
        const c = document.querySelector('canvas');
        const d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data;
        let left = null;
        for (let i = 0; i < d.length; i += 4) {
          if (d[i] > 180 && d[i + 1] > 150 && d[i + 2] < 120) {
            const x = (i / 4) % c.width;
            if (left === null || x < left) left = x;
          }
        }
        return left;
      });
      const x0 = await until(async () => { const v = await faceLeft(); return v !== null && v; });
      await page.keyboard.down('ArrowRight');
      const x1 = await until(async () => { const v = await faceLeft(); return v > x0 + 8 && v; });
      await page.keyboard.up('ArrowRight');
      check(true, `Hello: holding Right moves the face (x ${x0} → ${x1})`);
    });
    if (rom === 'Hello') await step('Hello brings its names', async () => {
      // A game built here knows its variables and labels: they're a lens,
      // and the disassembly uses them.
      await page.click('button:text-is("Lens")');
      await page.waitForSelector('td:text-is("player")');
      await page.click('button:text-is("CPU")');
      await page.waitForSelector('text=wait-for-frame');
      check(true, 'Hello: its variables are a lens, and the disassembly shows its names');
    });
  }

  await step('a ROM and its names file open together', async () => {
    const rom = path.join(siteDir, 'roms/cartridj/hopper.nes');
    const text = fs.readFileSync(path.join(siteDir, 'roms/cartridj/hopper.debug.edn'), 'utf8');
    const names = extra => ({name: 'mine.debug.edn', mimeType: 'text/plain',
                             buffer: Buffer.from(text.replace('{', '{' + extra))});
    const game = {name: 'mine.nes', mimeType: 'application/octet-stream', buffer: fs.readFileSync(rom)};
    const input = page.locator('input[type=file]').first();
    // names from another build are refused, but the game still plays
    await input.setInputFiles([names(':sha1 "0123" '), game]);
    await page.waitForSelector('.rom-name:has-text("mine")');
    await page.waitForSelector('text=/different build/');
    await page.click('button:text-is("Lens")');
    check(await page.locator('td:text-is("rt.state")').count() === 0, 'names from a different build are refused');
    // the right ones, by themselves, are for the game that's playing
    await input.setInputFiles([names('')]);
    await page.waitForSelector('td:text-is("rt.state")');
    check(await page.locator('text=/different build/').count() === 0, "a ROM's own names file gives it a lens");
  });

  await step('Star Run scrolls', async () => {
    // Run right: the camera follows, and the picture changes as the
    // background scrolls (the left edge of the screen shows other blocks).
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Star Run")');
    await page.waitForSelector('.rom-name:has-text("star-run")');
    await page.click('button:text-is("Lens")');
    const row = name => page.locator('tr', {has: page.locator(`td:text-is("${name}")`)});
    const state = () => row('rt.state').locator('select').inputValue();
    await until(async () => (await state()).includes('title'));
    await page.keyboard.down('Enter');
    await until(async () => (await state()).includes('playing'));
    await page.keyboard.up('Enter');
    const camera = async () => parseInt((await row('camera').locator('td').nth(2).textContent()).match(/\d+/)[0]);
    await page.keyboard.down('ArrowRight');
    const moved = await until(async () => { const c = await camera(); return c > 40 && c; });
    await page.keyboard.up('ArrowRight');
    check(true, `Star Run: running right moves the camera (x ${moved})`);
  });

  await step('rewind', async () => {
    // Star Run has just run right (above). Its camera's place says where in
    // the level we are.
    const row = name => page.locator('tr', {has: page.locator(`td:text-is("${name}")`)});
    const camera = async () => parseInt((await row('camera').locator('td').nth(2).textContent()).match(/\d+/)[0]);
    const notice = () => page.locator('.time-notice').textContent();
    const gone = async () => await page.locator('.time-notice').count() === 0;
    const c0 = await camera();
    await page.keyboard.down('r');
    await until(async () => (await notice()).startsWith('◀◀'));
    const c1 = await until(async () => { const c = await camera(); return c < c0 - 10 && c + 1; }, 20000);
    await page.keyboard.up('r');
    await until(gone);
    check(true, `holding R rewinds Star Run (camera ${c0} → ${c1 - 1})`);
    // and the game plays on from there
    await page.keyboard.down('ArrowRight');
    await until(async () => await camera() > c1 + 10);
    await page.keyboard.up('ArrowRight');
    check(true, 'letting go plays on from there');

    // a checkbox that's just been clicked doesn't keep the keys to itself
    const overlay = page.locator('.overlay-chooser input').first();
    await overlay.click();
    await page.keyboard.down('r');
    await until(async () => (await notice()).startsWith('◀◀'));
    await page.keyboard.up('r');
    await until(gone);
    await overlay.click();
    check(true, 'the keys still work after clicking a checkbox');

    // the button on the page
    const button = await page.locator('button:text-is("◀◀ Rewind")').boundingBox();
    const c2 = await camera();
    await page.mouse.move(button.x + 10, button.y + 10);
    await page.mouse.down();
    await until(async () => await camera() < c2 - 5);
    await page.mouse.up();
    await until(gone);
    check(true, 'and so does holding the Rewind button');

    // a gamepad, paused: how far the trigger is pressed sets the speed
    await page.click('button:text-is("Pause")');
    await page.evaluate(() => {
      window.pad = {index: 0, id: 'pretend pad', connected: true, mapping: 'standard', axes: [0, 0, 0, 0],
                    buttons: Array.from({length: 17}, () => ({pressed: false, value: 0}))};
      navigator.getGamepads = () => [window.pad];
    });
    const squeeze = (button, value) => page.evaluate(([b, v]) => { window.pad.buttons[b] = {pressed: v > 0, value: v}; }, [button, value]);
    const speed = async () => parseFloat((await notice()).match(/([\d.]+)×/)[1]);
    const back = async () => parseFloat((await notice()).match(/([\d.]+) s back/)[1]);
    await squeeze(6, 0.15);
    const slow = await until(speed);
    await squeeze(6, 1);
    const fast = await until(async () => { const s = await speed(); return s > slow && s; });
    const b0 = await until(async () => { const b = await back(); return b > 0.5 && b; });
    await squeeze(6, 0);
    await until(gone);
    check(slow < 0.5 && fast === 8, `a gentle L2 rewinds at ${slow}×, a full one at ${fast}×`);
    await squeeze(7, 0.6);
    await until(async () => (await notice()).startsWith('▶▶') && await back() < b0);
    await squeeze(7, 0);
    await until(gone);
    check(await page.locator('button:text-is("Run")').isEnabled(), 'R2 goes forward again, and the game stays paused');
    await page.click('button:text-is("Run")');

    // while it runs: back, forward again with both held, and back once R2 is
    // let go; then from one to the other with neither held for a moment
    await squeeze(6, 0.8);
    await until(async () => await back() > 1);
    await squeeze(7, 0.4);
    const b1 = await until(async () => (await notice()).startsWith('▶▶') && await back());
    await until(async () => await back() < b1 - 0.2);
    await squeeze(7, 0);
    await until(async () => (await notice()).startsWith('◀◀'));
    await page.evaluate(() => { window.pad.buttons[6] = {pressed: false, value: 0};
                                setTimeout(() => { window.pad.buttons[7] = {pressed: true, value: 0.4}; }, 80); });
    await until(async () => (await notice()).startsWith('▶▶') && await back() > 0);
    await squeeze(7, 0);
    await until(gone);
    check(await page.locator('button:text-is("Pause")').isEnabled(), 'L2 and R2 go back and forth without pausing, and then it plays on');

    await squeeze(7, 1);
    await until(async () => await speed() === 4);
    await squeeze(7, 0);
    await until(gone);
    check(true, 'and while it runs, R2 fast-forwards');
    await page.evaluate(() => { navigator.getGamepads = () => []; });
  });

  await step('performance readout', async () => {
    const line = name => page.locator('.performance tr', {has: page.locator(`th:text-is("${name}")`)}).locator('td').textContent();
    await page.click('.performance-switch input');
    const fps = await until(async () => parseInt(await line('fps')));
    check(fps > 0 && parseFloat(await line('frame')) > 0 && await line('core') === 'NES.cljs',
          `the performance readout has numbers (${fps} fps, ${await line('frame')} a frame, load ${await line('load')})`);
    await page.click('button:text-is("Pause")');
    await until(async () => (await line('fps')) === '–');
    await page.click('button:text-is("Run")');
    await page.click('.performance-switch input');
    await page.locator('.performance').waitFor({state: 'detached'});
    check(true, 'it stops when the game does, and can be turned off');
  });

  await step('lenses for zipped games, and other versions', async () => {
    // The zip here is stored, not compressed: the format's plainest kind.
    const zip = (name, data) => {
      const n = Buffer.from(name), local = Buffer.alloc(30), dir = Buffer.alloc(46), end = Buffer.alloc(22);
      local.writeUInt32LE(0x04034b50, 0); local.writeUInt32LE(data.length, 18); local.writeUInt32LE(data.length, 22);
      local.writeUInt16LE(n.length, 26);
      dir.writeUInt32LE(0x02014b50, 0); dir.writeUInt32LE(data.length, 20); dir.writeUInt32LE(data.length, 24);
      dir.writeUInt16LE(n.length, 28);
      end.writeUInt32LE(0x06054b50, 0); end.writeUInt16LE(1, 8); end.writeUInt16LE(1, 10);
      end.writeUInt32LE(46 + n.length, 12); end.writeUInt32LE(30 + n.length + data.length, 16);
      return Buffer.concat([local, n, data, dir, n, end]);
    };
    const open = (name, buffer) => page.locator('input[type=file]').first()
      .setInputFiles([{name, mimeType: 'application/octet-stream', buffer}]);
    const croom = fs.readFileSync(path.join(siteDir, 'roms/croom/croom.nes'));
    await page.click('button:text-is("Lens")');
    // with something extra on the end, as some files have
    await open('one.zip', zip('zipped.nes', Buffer.concat([croom, Buffer.alloc(128)])));
    await page.waitForSelector('.rom-name:has-text("zipped")');
    await page.waitForSelector('button:text-is("Board")');
    check(true, 'a zipped game gets its lenses');
    // one byte of its tiles different: a version we don't know
    const other = Buffer.from(croom);
    other[other.length - 1] ^= 1;
    await open('two.zip', zip('other.nes', other));
    await page.waitForSelector('.rom-name:has-text("other")');
    await page.waitForSelector('text=/no lens of its own/');
    check(await page.locator('button:text-is("Board")').count() === 0, "a version we don't know doesn't");
    await page.selectOption('select.treat-as', {label: 'Concentration Room'});
    await page.click('button:text-is("Board")');
    await page.waitForSelector('text=/These lenses are for/');
    check(true, 'unless you say what it is');
  });

  await step('a lens file of your own', async () => {
    // The guide's first example, as somebody following it would have it
    const guide = await browser.newPage();
    guide.on('pageerror', e => errors.push(e.message));
    await guide.goto(url + 'lenses.html');
    const text = await guide.locator('pre.file').first().textContent();
    check(await guide.locator('img').evaluateAll(is => is.every(i => i.complete && i.naturalWidth > 0)), "the guide's pictures are there");
    await guide.close();
    const open = t => page.locator('.lens-files input[type=file]')
      .setInputFiles([{name: 'mine.edn', mimeType: 'text/plain', buffer: Buffer.from(t)}]);
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Concentration Room")');
    await page.waitForSelector('.rom-name:has-text("croom")');
    await page.click('button:text-is("Lens")');
    await open(text);
    await page.waitForSelector('td:text-is("tries-left")');
    check(true, 'a lens file can be opened');
    await open(text.replace(':u8', ':u7'));
    const why = await page.locator('.lens-refused').innerText();
    check(why.includes('My lens, :tries-left') && await page.locator('td:text-is("tries-left")').count() === 1,
          'a bad one says why, and the one before is still used');
    await page.click('button[aria-label="Close mine.edn"]');
    await page.click('.lens-refused button');
    await page.locator('button:has-text("My lens")').waitFor({state: 'detached'});
    check(true, 'and closed');
  });

  // Which emulator the game is running on, from the CPU tab
  const machine = async (p = page) => {
    await p.click('button:text-is("CPU")');
    return p.locator('input[name="machine"]:checked').getAttribute('value');
  };

  await step("NES.cljs's own console", async () => {
    // Games run on our own CPU, PPU and sound chip unless you say otherwise.
    check(await machine() === 'nes-cljs', "games run on NES.cljs's own console");
    await page.waitForSelector('text=/nes\\.machine/');
    await page.click('button:text-is("PPU")');
    const f0 = await frame();
    const f1 = await until(async () => { const f = await frame(); return f > f0 + 10 && f; });
    const colors = await until(async () => { const n = await colorsOnScreen(); return n > 3 && n; });
    check(true, `NES.cljs's own console runs Star Run (frame ${f0} → ${f1}, ${colors} colors)`);

    // its sound chip: Star Run plays music once the game starts
    // (nobody has turned sound on: it is, unless you turn it off)
    await page.waitForSelector('text=/Sound on/');
    await page.keyboard.press('Enter', {delay: 200});
    await page.evaluate(() => { window.heard = {samples: 0, peak: 0}; });
    const heard = await until(() => page.evaluate(() => window.heard.samples > 24000 && window.heard.peak > 0.02 && window.heard));
    check(true, `and its sound chip can be heard (loudest sample ${heard.peak.toFixed(2)})`);

    // the Sound tab shows what each channel is playing, and mutes them
    await page.click('button:text-is("Sound")');
    const card = id => page.locator(`[data-channel="${id}"]`);
    const note = await until(async () => { const t = await card('triangle').innerText(); const m = t.match(/^[A-G]#?\d$/m); return m && m[0]; });
    check(true, `the Sound tab names the note the triangle is playing (${note})`);
    await card('triangle').locator('button:text-is("Mute")').click();
    await card('triangle').locator('button:text-is("Unmute")').click();
    await page.click('text=/Sound on/');
    // Check it against jsnes for a while: no differences
    await page.click('button:text-is("CPU")');
    await page.click('button:text-is("Check against jsnes as you play")');
    const same = async () => { const t = await page.locator('text=/frames the same so far/').first().textContent(); return parseInt(t.match(/(\d+) frames/)[1]); };
    const n = await until(async () => { const k = await same(); return k > 30 && k; }, 20000);
    check(true, `checked against jsnes: ${n} frames the same`);
    await page.click('button:text-is("Stop checking")');
    // A cartridge with a mapper chip: the 240p Test Suite is mapper 2
    // (UxROM), switching banks of program ROM as it goes
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("240p Test Suite")');
    await page.waitForSelector('.rom-name:has-text("240pee")');
    await page.click('button:text-is("PPU")');
    const g0 = await frame();
    await until(async () => { const f = await frame(); return f > g0 + 10 && f; });
    const shown = await until(async () => { const n = await colorsOnScreen(); return n > 3 && n; });
    check(true, `NES.cljs's own console runs the 240p Test Suite, mapper 2 (${shown} colors)`);
  });

  await step('jsnes', async () => {
    // Choosing jsnes is remembered the next time the page is opened...
    await page.click('button:text-is("CPU")');
    await page.click('input[name="machine"][value="jsnes"]');
    await page.waitForSelector('text=/jsnes is a JavaScript emulator/');
    await page.reload();
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Hello")');
    await page.waitForSelector('.rom-name:has-text("hello")');
    check(await machine() === 'jsnes', 'choosing jsnes is remembered');
    await until(async () => (await colorsOnScreen()) > 1);
    // ...and so is changing back
    await page.click('input[name="machine"][value="nes-cljs"]');
    await page.waitForSelector('text=/nes\\.machine/');

    // A cartridge type our console doesn't have (Hello, its header changed
    // to say mapper 11) goes to jsnes by itself; the next game doesn't.
    const rom = fs.readFileSync(path.join(siteDir, 'roms/cartridj/hello.nes'));
    rom[6] = (rom[6] & 0x0F) | 0xB0;
    rom[7] = rom[7] & 0x0F;
    await page.locator('input[type=file]').first().setInputFiles([{name: 'color-dreams.nes', mimeType: 'application/octet-stream', buffer: rom}]);
    await page.waitForSelector('.rom-name:has-text("color-dreams")');
    await page.waitForSelector('text=/own console doesn\'t have yet \\(mapper 11/');
    check(await machine() === 'jsnes', "a cartridge our console can't run goes to jsnes");
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Hello")');
    await page.waitForSelector('.rom-name:has-text("hello")');
    check(await machine() === 'nes-cljs', 'and the next game is back on ours');

    // The Schematic's live traffic: the wires have numbers, and the bus log fills
    await page.click('button:text-is("Schematic")');
    await page.click('label:has-text("Show live traffic") input');
    await page.waitForSelector('text=/Live: traffic per second/');
    await page.waitForSelector('svg text:text-matches("^R [0-9.]+[kM]?/s · W ")');
    await page.waitForSelector('td:text-is("OAMDMA")');
    await page.click('label:has-text("Show live traffic") input');
    await page.waitForSelector('text=/Live traffic is off/');
    check(await machine() === 'nes-cljs', "the Schematic shows live traffic on NES.cljs's own console");
  });

  await step('Star Tower plays', async () => {
    // Ladders: walk to one, hold Up, and the player is climbing.
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Star Tower")');
    await page.waitForSelector('.rom-name:has-text("tower")');
    await page.click('button:text-is("Lens")');
    const row = name => page.locator('tr', {has: page.locator(`td:text-is("${name}")`)});
    const state = () => row('rt.state').locator('select').inputValue();
    await until(async () => (await state()).includes('title'));
    await page.keyboard.down('Enter');
    await until(async () => (await state()).includes('playing'));
    await page.keyboard.up('Enter');
    // The player starts two blocks left of a ladder. Run right holding Up
    // too, as a player would: it gets on as it reaches the ladder. (Letting
    // go of Right first could slide past it: the player slows down, it
    // doesn't stop dead.)
    await page.keyboard.down('ArrowRight');
    await page.keyboard.down('ArrowUp');
    await until(() => row('player.climbing').locator('input').isChecked());
    await page.keyboard.up('ArrowUp');
    await page.keyboard.up('ArrowRight');
    check(true, 'Star Tower: Up at a ladder climbs it');
  });

  await step('Alienscape draws', async () => {
    // A room from an art pack (PNG files turned into tiles when the art was
    // imported): a lot more colors on screen than the hand-drawn games.
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Alienscape")');
    await page.waitForSelector('.rom-name:has-text("alienscape")');
    await page.click('button:text-is("Lens")');
    const state = () => page.locator('tr', {has: page.locator('td:text-is("rt.state")')}).locator('select').inputValue();
    await until(async () => (await state()).includes('title'));
    await page.keyboard.down('Enter');
    await until(async () => (await state()).includes('playing'));
    await page.keyboard.up('Enter');
    const colors = await until(async () => { const n = await colorsOnScreen(); return n >= 8 && n; });
    check(true, `Alienscape: the room draws (${colors} colors)`);
  });

  await step('Star Hopper plays', async () => {
    // The platform game: Start begins play, the hopper stands on the floor,
    // and A makes it jump (its own variables say so, in the Lens tab).
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Star Hopper")');
    await page.waitForSelector('.rom-name:has-text("hopper")');
    await page.click('button:text-is("Lens")');
    const row = name => page.locator('tr', {has: page.locator(`td:text-is("${name}")`)});
    // (the state is shown in a dropdown: its value is the one selected)
    const state = () => row('rt.state').locator('select').inputValue();
    await until(async () => (await state()).includes('title'));
    await page.keyboard.down('Enter');
    await until(async () => (await state()).includes('playing'));
    await page.keyboard.up('Enter');
    const grounded = () => row('player.on-ground').locator('input').isChecked();
    await until(grounded);
    // A jump lasts about half a second, which a slow machine could miss
    // between two looks. So keep pressing A, looking straight after each
    // press, until it's seen in the air.
    await until(async () => {
      await page.keyboard.down('KeyX');
      await page.waitForTimeout(150);
      const inAir = !(await grounded());
      await page.keyboard.up('KeyX');
      return inAir;
    }, 20000);
    await until(grounded);
    check(true, 'Star Hopper: Start begins play; A jumps, and it lands again');
  });

  await step('the ladder', async () => {
    // The smallest cartridge loads and runs (doing nothing); the next rung
    // up colors the screen.
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("nil")');
    await page.waitForSelector('.rom-name:has-text("nil")');
    await page.click('button:text-is("CPU")');
    const f0 = await frame();
    await until(async () => (await frame()) > f0 + 10);
    check(true, 'the ladder: nil runs');
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("color")');
    await page.waitForSelector('.rom-name:has-text("color")');
    const blue = await until(() => page.evaluate(() => {
      const c = document.querySelector('canvas');
      const d = c.getContext('2d').getImageData(128, 120, 1, 1).data;
      return d[2] > 150 && d[2] > d[0] && [d[0], d[1], d[2]].join(',');
    }));
    check(true, `the ladder: color turns the screen blue (rgb ${blue})`);
  });

  await step('overlays', async () => {
    // Shapes drawn over the picture from memory: a box for each sprite.
    // (A game's own overlays, like Catch's touch boxes, are code, so they
    // only come with a game run from the toolkit's REPL, not a .nes file.)
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Catch the Stars")');
    await page.waitForSelector('.rom-name:has-text("catch")');
    await page.keyboard.down('Enter');
    await page.waitForTimeout(150);
    await page.keyboard.up('Enter');
    await page.click('.overlay-chooser label:has-text("Sprites")');
    const boxes = await until(async () => { const n = await page.locator('.overlay-layer rect').count(); return n >= 4 && n; });
    check(true, `overlays: a box for each sprite (${boxes} boxes)`);
  });

  await step('painting a tile', async () => {
    // In the Tiles tab, paint the top left pixel of the Hello ROM's face
    // tile: the tile's text changes, and the cartridge is marked changed.
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Hello")');
    await page.waitForSelector('.rom-name:has-text("hello")');
    await page.click('button:text-is("Tiles (CHR)")');
    // tile 1 is the second tile of pattern table 0 (each is 16 pixels wide here)
    await page.locator('canvas').nth(1).click({position: {x: 24, y: 8}});
    await page.waitForSelector('text=Paint tile $01');
    const text = () => page.locator('.tile-text').textContent();
    const before = await text();
    await page.locator('.tile-color-on').waitFor();
    await page.click('.tile-editor button:text-is("3")');
    await page.locator('.tile-paint > div').first().dispatchEvent('pointerdown', {buttons: 1, pointerId: 1});
    const after = await until(async () => { const t = await text(); return t !== before && t; });
    check(after.startsWith('["3'), `painting a tile: the pixel changes (${after.slice(0, 12)}…)`);
    await page.waitForSelector('text=Changed in the cartridge too');
    await page.click('button:text-is("Cartridge")');
    await page.waitForSelector('text=Download the changed ROM');
    check(true, 'painting a tile: the change goes into the cartridge');
  });

  await step('Catch the Stars plays', async () => {
    // A whole game built in the page: the title screen draws, and Start
    // begins play (the game's own variables say so, in the Lens tab).
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Catch the Stars")');
    await page.waitForSelector('.rom-name:has-text("catch")');
    await until(async () => (await colorsOnScreen()) > 3);
    await page.click('button:text-is("Lens")');
    // (the state is shown in a dropdown: its value is the one selected)
    const state = () => page.locator('tr', {has: page.locator('td:text-is("rt.state")')}).locator('select').inputValue();
    await until(async () => (await state()).includes('title'));
    await page.keyboard.down('Enter');
    await until(async () => (await state()).includes('playing'));
    await page.keyboard.up('Enter');
    check(true, 'Catch the Stars: title screen, then Start begins play');
  });
  // (the steps below expect Concentration Room to be the game loaded)
  await step('back to Concentration Room', async () => {
    await page.click('button:text-is("Samples ▾")');
    await page.click('button:text-is("Concentration Room")');
    await page.waitForSelector('.rom-name:has-text("croom")');
  });

  await step('emulation runs', async () => {
    // Frames should be advancing: 30 more within a few seconds.
    await page.click('button:text-is("CPU")');
    const f0 = await frame();
    const f1 = await until(async () => { const f = await frame(); return f > f0 + 30 && f; });
    check(true, `emulation runs (frame ${f0} → ${f1})`);
  });

  // Every tab renders without errors.
  for (const tab of ['Schematic', 'Cartridge', 'CPU', 'PPU', 'Sound', 'Code', 'Instructions', 'Memory', 'Lens',
                     'Tiles (CHR)', 'Sprites (OAM)', 'Background', 'Palettes']) {
    await step(`${tab} tab`, async () => {
      const before = errors.length;
      await page.click(`button:text-is("${tab}")`);
      await page.waitForSelector('.inspector-body > *');
      await page.waitForTimeout(200);   // let it draw a frame or two
      check(errors.length === before, `${tab} tab renders`);
    });
  }

  await step('pause / step / run', async () => {
    await page.click('button:text-is("Pause")');
    await page.waitForSelector('button:text-is("Run")');
    await page.click('.step-buttons button:text-is("instruction")');
    await page.click('.step-buttons button:text-is("line")');
    await page.click('.step-buttons button:text-is("frame")');
    await page.click('button:text-is("Run")');
    await page.waitForSelector('button:text-is("Pause")');
    check(true, 'pause / step / run');
  });

  await step('breakpoint', async () => {
    // Stop at the start of the NMI handler, which runs every frame.
    await page.click('button:text-is("CPU")');
    const nmi = (await page.locator('tr:has(td:text-is("NMI")) td').nth(1).textContent()).match(/\$[0-9A-F]{4}/)[0];
    await page.selectOption('form select', 'exec');
    // Now and then the form comes up empty again after being filled in
    // (about one run in ten; not yet understood), so fill it until it takes.
    await until(async () => {
      await page.fill('form input[placeholder="$addr"]', nmi);
      await page.waitForTimeout(100);
      return page.locator('form button:text-is("Add")').isEnabled();
    });
    await page.click('form button:text-is("Add")');
    await page.waitForSelector('text=Stopped at a breakpoint:');
    const pc = (await page.locator('[title^="Program counter"] div').nth(1).textContent()).trim();
    check(pc === nmi, `breakpoint: stops at the NMI handler (${nmi}, PC ${pc})`);
    await page.click('button[title="Remove"]');
    await page.click('button:text-is("Continue")');
    await page.waitForSelector('button:text-is("Pause")');
  });

  await step('code log', async () => {
    // Record some play, then follow the code: routines turn up.
    await page.click('button:text-is("Code")');
    await page.click('button:text-is("● Record")');
    await until(async () => {
      const t = await page.locator('text=/frames recorded/').textContent();
      return parseInt(t) > 60;
    });
    await page.click('button:text-is("■ Stop recording")');
    await page.click('button:has-text("Find routines")');
    const rows = page.locator('h4:text("Routines") + div table tbody tr');
    const n = await until(async () => { const c = await rows.count(); return c > 5 && c; });
    check(true, `code log: finds routines (${n} listed)`);

    // The log downloads as a file in each format.
    const download = async (label) => {
      await page.click('button:text-is("Download log ▾")');
      const [file] = await Promise.all([page.waitForEvent('download'), page.click(`button:text-is("${label}")`)]);
      return [file.suggestedFilename(), fs.readFileSync(await file.path())];
    };
    const [tableName, table] = await download('Full log');
    const rows0 = table.toString().split('\n');
    check(tableName.endsWith('.code-log.tsv') && rows0[0] === '# NES code log, version 1' && rows0.length > 100,
      `code log: downloads the full log (${tableName}, ${rows0.length} lines)`);
    const [fceuxName, fceux] = await download('For FCEUX');
    const [mesenName, mesen] = await download('For Mesen');
    check(fceuxName.endsWith('.fceux.cdl') && mesenName.endsWith('.mesen.cdl')
      && mesen.subarray(0, 5).toString() === 'CDLv2' && mesen.length === fceux.length + 9,
      `code log: downloads for FCEUX and Mesen (${fceux.length} and ${mesen.length} bytes)`);
  });

  await step('ClojureScript CPU', async () => {
    // Swap in NES.cljs's own 6502: the game keeps running, and a short
    // run with each CPU gives identical pictures and RAM. (The choice of
    // CPU is for games running on jsnes.)
    await page.click('button:text-is("CPU")');
    await page.click('input[name="machine"][value="jsnes"]');
    await page.click('text=NES.cljs\'s own 6502');
    const f0 = await frame();
    await until(async () => (await frame()) > f0 + 30);
    await page.click('button:text-is("Compare the two CPUs")');
    const verdict = await until(async () => {
      const t = await page.locator('text=/identical|they differ/').first().textContent().catch(() => '');
      return t.trim();
    }, 120000);
    check(verdict.includes('identical'), `ClojureScript CPU runs, and matches jsnes (${verdict.slice(0, 60)})`);
    await page.click('text=jsnes\'s 6502');
    // back to our console for the rest
    await page.click('input[name="machine"][value="nes-cljs"]');
    await page.waitForSelector('text=/nes\\.machine/');
  });

  await step('lens editing', async () => {
    // Pause, set Concentration Room's tries-left to 42.
    await page.click('button:text-is("Pause")');
    await page.click('button:text-is("Lens")');
    await page.click('button:text-is("Pointer & score")');
    const tries = page.locator('tr', {has: page.locator('td:text-is("tries-left")')});
    await tries.locator('span[title^="Click to change"]').click();
    await tries.locator('input').fill('42');
    await tries.locator('input').press('Enter');
    const text = await until(async () => {
      const t = (await tries.locator('td').nth(2).textContent()).trim();
      return t.startsWith('42') && t;
    });
    check(true, `lens: editing a value writes it (${text})`);
    await page.click('button:text-is("Run")');
  });

  await step('big screen', async () => {
    // The inspectors move into a drawer at the bottom.
    await page.click('button:text-is("Big screen")');
    await page.click('.drawer-handle');
    await page.waitForSelector('.drawer .inspector');
    const drawerH = await page.locator('.drawer').evaluate(e => e.offsetHeight);
    check(drawerH > 100, `big screen: the inspector drawer opens (${drawerH}px)`);
    await page.click('.drawer-handle');
    await page.click('button:text-is("Exit big screen")');
    await page.waitForSelector('.app-main > .inspector');
    check(true, 'big screen: back to normal');
  });

  await step('touch controller', async () => {
    // A phone: the on-screen controller appears, and pressing it presses
    const phone = await browser.newContext({viewport: {width: 412, height: 915}, hasTouch: true, isMobile: true});
    const p = await phone.newPage();
    p.on('pageerror', e => errors.push(e.message));
    await p.goto(url);
    await p.click('button:text-is("Samples ▾")');
    await p.click('button:text-is("Concentration Room")');
    await p.waitForSelector('.touchpad');
    // a finger on the middle of A (the controller works out what's under it)
    const touch = (type) => p.locator('.tp-a').evaluate((el, type) => {
      const r = el.getBoundingClientRect();
      el.dispatchEvent(new PointerEvent(type, {pointerId: 1, pointerType: 'touch', bubbles: true, cancelable: true,
                                               clientX: r.left + r.width / 2, clientY: r.top + r.height / 2}));
    }, type);
    await touch('pointerdown');
    // wait for the page to redraw the button as pressed
    const held = await until(async () => {
      const t = await p.locator('.tp-on').allTextContents();
      return t.includes('A') && t;
    }).catch(() => []);
    await touch('pointerup');
    check(held.includes('A'), `touch controller: shown on a phone, A presses (${held.join(' ')})`);
    await phone.close();
  });

  check(errors.length === 0, `no errors in the page${errors.length ? ':\n  ' + errors.join('\n  ') : ''}`);
} finally {
  await browser.close();
  server.close();
}

if (problems.length) {
  console.error(`\n${problems.length} problem(s)` +
                (fs.existsSync(shotDir) ? `; screenshots in ${shotDir}` : ''));
  process.exit(1);
}
console.log('\nsmoke test passed');
