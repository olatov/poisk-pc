# Poisk PC Emulator

An emulator for the [Poisk](https://en.wikipedia.org/wiki/Poisk_%28computer%29) — an IBM PC compatible computer designed by PO Electronmash (Kyiv, Ukraine) in the late 1980s to early 1990s.

![Version](https://img.shields.io/badge/version-0.9-blue) ![License](https://img.shields.io/badge/license-MIT-green)

## Features

- **Accurate CPU emulation** — Built on [pas8088](https://github.com/olatov/pas8088), an Intel 8088 emulator written in Free Pascal
- **Graphics & Audio** — Powered by [ray4laz](https://github.com/GuvaCode/ray4laz) (RayLib for Lazarus/Free Pascal)
- **Hardware support**:
  - CGA-compatible video controller (with limitations determined by Poisk's hardware)
  - Timer (PIT 8253)
  - Keyboard controller
  - Floppy disk controller (B504)
  - XT-IDE hard disk controller
  - Cassette tape interface
  - PC Speaker audio
- **Display effects** — Scanlines, RGBI/RGB/CGA/composite display types, 4:3 aspect ratio correction
- **Cross-platform** — Linux, Windows, and macOS support

## Screenshots

<p align="center">
  <img width="32%" alt="1" src="https://github.com/user-attachments/assets/fbf3117a-852f-4302-b7b4-0d28ed7e9675" />
  <img width="32%" alt="2" src="https://github.com/user-attachments/assets/b66d8181-eeb6-457a-b1a1-a4345f78a732" />
  <img width="32%" alt="3" src="https://github.com/user-attachments/assets/f3381f94-f572-4146-8765-b3cab900b382" />
</p>
<p align="center">
  <img width="32%" alt="4" src="https://github.com/user-attachments/assets/24dac001-80a0-4064-b407-73251044c49f" />
  <img width="32%" alt="5" src="https://github.com/user-attachments/assets/85a11ebf-7438-4fa4-82e1-c4be8404bf4c" />
  <img width="32%" alt="6" src="https://github.com/user-attachments/assets/d52cd525-20c4-4999-a60f-6fc8f5b098f5" />
</p>

## Quick Start

### Download Pre-built Binaries

Download the latest release from the releases page and extract the archive. 

### Running the Emulator

Run the binary for your operating system with a BIOS ROM file:

```bash
# Linux
./poisk-linux-x86_64 --bios-rom=rom/demo.rom

# macOS
./poisk-darwin-universal --bios-rom=rom/demo.rom

# Windows
poisk-windows-x86_64.exe --bios-rom=rom/demo.rom
```

If a window appears with "POISK Demo ROM" and color bars, the emulator is working correctly.

For a full system, you'll need the original ROMs (not included). Put them in the `rom`
folder (of the current directory, or next to the executable) under these names, and they are
loaded without any options:

| File | Loaded |
|---|---|
| `bios-1991.rom`, `bios-1989.rom` | BIOS of the `--revision` chosen (default 1991) |
| `fdc-b504.rom` | with any floppy or hard disk image attached |
| `hdc-xtide.rom` | with a hard disk image attached |

```bash
./poisk-linux-x86_64
./poisk-linux-x86_64 --fda=dos.img
```

The `--bios-rom`, `--fdc-rom` and `--hdc-rom` options load a ROM from another file.

### macOS Security Note

On macOS, you may need to remove the quarantine attribute: 

```bash
xattr -c poisk-darwin-universal
```

## Command-Line Options

### Hardware Configuration
```
--model=<128|512>      128 or 512 KB on-board RAM (default: 128)
--ramsize=<size>       Set RAM size in KB (32-640, default: on-board size);
                       RAM beyond on-board is an expansion card
--contention=<n>       CPU T-states lost per access to on-board RAM
                       (0 disables, default: 2.45)
--bios-rom=<file>      Load BIOS ROM file (default: rom/bios-<revision>.rom)
--revision=<1991|1989> Board and BIOS revision: keyboard layout and palette PROM
                       (default: 1991)
--fdc-rom=<file>       Load FDC (Floppy Disk Controller) ROM, used with any disk
                       attached (default: rom/fdc-b504.rom)
--hdc-rom=<file>       Load HDC (Hard Disk Controller) ROM, used with a hard disk
                       attached (default: rom/hdc-xtide.rom)
```

### Storage Devices
```
--cartridge=<file>     Load cartridge ROM image
--fda=<file>           Mount floppy disk image as drive A:
                       (supports 360KB and 720KB formats)
--fdb=<file>           Mount floppy disk image as drive B: 
                       (supports 360KB and 720KB formats)
--hdmaster=<file>      Mount hard disk image as master drive
                       (CHS geometry: 16 heads, 63 sectors/track)
                       (loads the HDC ROM and the FDC ROM, which provides INT 13h)
--hdslave=<file>       Mount hard disk image as slave drive
                       (CHS geometry:  16 heads, 63 sectors/track)
                       (loads the HDC ROM and the FDC ROM, which provides INT 13h)
--tape=<file>          Load cassette tape file (PCM WAV format)
```

### Display Options
```
--window=<mode>        Window mode: "full" for fullscreen,
                       or "WIDTHxHEIGHT" (e.g., "720x576")
--aspect               Use 4:3 aspect ratio correction
--display=<type>       Monitor: rgbi (default), rgb (no intensity, as a TV via
                       SCART), cga (brown) or composite (grayscale)
--no-scanlines         Disable scanline effect (enabled by default)
--no-texture-filter    Disable bilinear texture filtering (enabled by default)
```

### Performance
```
--turbo                Enable turbo mode (higher CPU speed)
```

### Help
```
-h, --help             Show this help message
```

## Keyboard Shortcuts

All shortcuts require holding **F11** key: 

### System Control
- **F11 + Esc** — Exit emulator
- **F11 + F1** — Reset computer
- **F11 + P** — Pause/unpause emulation
- **F11 + T** — Toggle turbo mode

### Cassette Tape
- **F11 + F5** — Play/stop tape
- **F11 + F6** — Rewind tape (10 seconds back)
- **F11 + F7** — Fast-forward tape (10 seconds forward)
- **F11 + F8** — Show current tape position

While the tape is playing or recording, the CPU runs at a fixed speed close to
a real Poisk, whatever the turbo and CPU speed settings. The BIOS tape routine
polls for signal edges in a loop with a fixed iteration count, so it fails at
other speeds.

### Display
- **F11 + F** — Toggle fullscreen
- **F11 + A** — Toggle 4:3 aspect ratio correction
- **F11 + D** — Cycle display type: RGBI, RGB, CGA, composite
- **F11 + S** — Toggle scanlines effect
- **F11 + Y** — Toggle texture filtering (bilinear/point)

### Audio
- **F11 + M** — Mute/unmute sound
- **F11 + 9** — Decrease volume
- **F11 + 0** — Increase volume

## Building from Source

### Prerequisites

- [Free Pascal Compiler](https://www.freepascal.org/) (FPC) 3.2.0 or later
- [Lazarus IDE](https://www.lazarus-ide.org/) (optional, for GUI development)
- Git

### Dependencies

The project depends on:
- [pas8088](https://github.com/olatov/pas8088) — Intel 8088 CPU emulator
- [ray4laz](https://github.com/GuvaCode/ray4laz) — RayLib bindings for Free Pascal

### Build Steps

#### Using Docker (Linux hosts only)

```bash
./build.sh
```

The compiled binary will be in the `out/` directory.

**Note:** The Docker build script is currently configured for Linux x86_64 targets only. 

#### Manual Build (Linux)

1. Clone the repository:
```bash
git clone https://github.com/yourusername/poisk-pc. git
cd poisk-pc
```

2. Clone dependencies:
```bash
cd deps
git clone https://github.com/olatov/pas8088.git
git clone https://github.com/GuvaCode/ray4laz.git
cd ray4laz
git checkout 5.6.2
cd ../.. 
```

3. Compile for Linux x86_64:
```bash
cd src
fpc -O2 -CX -XX -Xs poisk.lpr \
    -Fudeps/pas8088/src/pas8088 \
    -Fudeps/ray4laz/source \
    -Fldeps/ray4laz/libs/x86_64-linux
```

**Note:** For Windows or macOS builds, adjust the library path (`-Fl` option) to point to the appropriate platform directory in `deps/ray4laz/libs/`.

#### Using Lazarus IDE

1. Open `src/poisk.lpi` in Lazarus IDE
2. Set project options to include the dependency paths
3. Run → Build (Shift+F9)

## Project Structure

```
├── src/              # Source code
│   ├── poisk.lpr     # Main program
│   ├── memory.pas    # Memory management
│   ├── videocontroller.pas
│   ├── keyboard.pas
│   ├── timer.pas
│   └── ... 
├── deps/             # Dependencies (pas8088, ray4laz)
├── release/          # Pre-built binaries
└── build.sh          # Docker build script
```

## Technical Details

### System Specifications

- **CPU**:  Intel 8088 (turbo mode available)
- **RAM**:  Configurable (default 128 KB)
- **Memory contention**: on-board RAM is shared with the video controller, so
  the CPU runs slower from it than from an expansion card. 32 KB of it is
  remapped to `B800`. The 128 KB board (`--model=128`) can take uncontended
  expansion RAM (`--ramsize` above 128); on the 512 KB board (`--model=512`) all
  on-board RAM is contended. The defaults reproduce real Checkit 3.0 results:
  294 Dhrystones on a 128 KB board with a 512 KB card (`--ramsize=640`), and 212
  on a 512 KB board.
- **Video**: CGA-compatible (640×200 mono, 320×200 4-color)
- **Storage**: Floppy disks (360KB ; 720KB), XT-IDE hard disks
- **Audio**: PC Speaker with PWM

## Tips

- If you hear a click from the speaker when pressing keys, press **F4** to toggle the BIOS keyboard click feature
- For extra performance, enable turbo mode with **F11 + T**
- Use scanlines and 4:3 aspect ratio for an authentic retro experience

## FAQ

**Q:  It says on the screen that I need to press "BK", what is this?**  
A: BK means CR (Carriage Return), essentially it's the "Enter" key on your keyboard. 

**Q: How do I switch the keyboard layout to Cyrillic and back?**  
A: Right Ctrl key (Right Command on macOS), with either BIOS. With BIOS v1991 the screen background color changes to blue when Cyrillic is active.

**Q: The keys are all wrong with the 1989 BIOS. What do I do?**  
A: Start the emulator with `--revision=1989`. The 1989 BIOS reads the same key matrix as a different (GOST) keyboard:

- The digit row works like the Russian typewriter layout: punctuation without Shift, digits with Shift.

  | Host key | `` ` `` | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 0 | - | = | Num * |
  |---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
  | Plain | `(` | `)` | `-` | `/` | `"` | `:` | `,` | `.` | `_` | `?` | `%` | `!` | `;` | `*` |
  | Shift | `+` | `1` | `2` | `3` | `4` | `5` | `6` | `7` | `8` | `9` | `0` | `=` | `$` | `#` |
  | SHIFT2 | `'` | `&` | `@` | `^` | `{` | `}` | `\` | `<` | `>` | `\|` | `[` | `]` | `` ` `` | `~` |

- Hold Right Alt for SHIFT2. Right Ctrl (Right Command on macOS) toggles РУС/ЛАТ.
- In РУС mode, `[ ] ; ' , . /` type Х Ъ Ж Э Б Ю Ё. These keys type nothing in ЛАТ mode.
- `\` types `\`; Num / types `/`; Num + and Num - are the keypad keys; Print Screen is PrtSc (`*` without Shift).

**Q: I tried loading from tape, it said the file was found, but never loaded. Why?**  
A:  After you press the F1 (Load from tape), you must enter the file name _exactly_ as on tape. E.g.  'BASIC' (uppercase!) for BASIC.

**Q: I tried to boot into a disk OS but the machine froze in the process. Why?**  
A:  The default of 128KB RAM is insufficient for many operating systems (MS-DOS 5+, FreeDOS, ELKS). Add `--ramsize=640` to the command line.

**Q: I've booted into DOS and found that the hard disk is assigned the E: letter. Why not C:  as I'd expect?**  
A:  This is a quirk of the POISK BIOS which defines four floppy drives (A-D). Therefore, the hard disk gets the first available letter (E) after those.  In practice, this affects DOS 3.30 and earlier.  In DOS 5. 0 or later, or FreeDOS, you will get to see the C: drive.

**Q: Can I install Windows onto this? **  
A: Windows 3.0 or earlier will possibly work, although the experience isn't going to be great, given there is no mouse emulation at this point. 

## Known issues
- PC speaker emulation is far from perfect. The sound is there but can be somewhat choppy and distorted.
- Mouse is not (yet) supported.

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details. 

## Acknowledgments

- [pas8088](https://github.com/olatov/pas8088) — Intel 8088 CPU emulator by Oleg Latov
- [ray4laz](https://github.com/GuvaCode/ray4laz) — RayLib bindings for Free Pascal by GuvaCode
- [RayLib](https://www.raylib.com/) — Graphics library by raysan5

## Links

- [Poisk Computer (Wikipedia)](https://en.wikipedia.org/wiki/Poisk_%28computer%29)
- [Free Pascal](https://www.freepascal.org/)
- [Lazarus IDE](https://www.lazarus-ide.org/)

---

Made with ❤️ using Free Pascal and RayLib