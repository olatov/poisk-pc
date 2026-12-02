# Poisk mainboard — architecture overview

Source: schematic sheet "POISK 8938/01", AcCom, sheet 2 of 2 (scan).
Net numbers in brackets (`[164]`) refer to the net labels on the sheet.
Items marked **(?)** are inferred from wiring that is hard to read or is defined
by PROM contents, so they need checking against the emulator or ROM dumps.

## Block diagram

```
 15 MHz ─► 8284 ─► CLK 5 MHz ─► 8088 (minimum mode)
            │                     │  RD/WR + IO/M → '257 → MRD/MWT/IORD/IOWT
            ├─ PCLK 2.5 MHz ─►÷2─► 1.25 MHz ─► 8253 CLK0/1/2
            └─ OSC 15 MHz ─► DRAM/video sequencer (counter + PROM)
                                     │
   CPU bus ──► addr latches ──► internal bus ──► buffers ──► 4 slots (X1..X4)
       │                        │
       │                        ├─ 8 KB EPROM (BIOS)
       │                        ├─ 8259 PIC, 8253 PIT, 2× 8255 PPI
       │                        ├─ NMI trap unit (ports 28h/29h/2Ah)
       │                        └─ 128 KB DRAM (64K×16) ◄─► video shifter ─► palette PROM ─► RGBI / composite
       └─ READY ◄── RAMRDY (CPU waits for its DRAM slot)
```

## CPU and clocks

| Part | Type (Soviet → Western) | Role |
|---|---|---|
| U9 | К1810ВМ88 | 8088 in **minimum mode** (MN/MX̄ pin 33 tied to VCC) |
| U4 | К1810ГФ84 | 8284 clock generator, 15 MHz crystal X1 |
| U14, U13 | 555ИР22 | '373 address latches (A8–A15, A0–A7), ALE [69] |
| U11 | 555АП6 | '245 driving A16–A19 and MRDC/MWTC/IORC/IOWC to the slots |
| U43 | 555АП6 | '245 between CPU AD0–7 and the internal data bus [61–68] |
| U8 | 555АП6 | '245 between the internal bus and the slot data lines; slots control it with EXBDSEL/ [73] |
| U15 | 555КП11 | '257 mux: IO/M [46] routes RD̄/WR̄ to MRD [40], MWT [41], IOWT [42], IORD [43] |
| U22 | 555КП11 | '257 for the trap/RAM strobes [97],[98],[142],[143], selected by A0 [204] (?) |

- CPU CLK = 15/3 = **5 MHz**. PCLK = 2.5 MHz. U10A divides PCLK by 2 to get **1.25 MHz** [55], which clocks all three PIT channels and also goes to the slots as PCLK/2 [74].
- OSC (15 MHz) [75/275] goes to the slots and drives the DRAM/video sequencer.
- **Minimum mode.** The schematic symbol is named "1810ВМ88MAX" and its pins carry max-mode labels (S0–S2, QS0/1, RQ/GT, LOCK), but the nets show the min-mode functions:

  | Pin | Symbol label | Net | Actual function |
  |---|---|---|---|
  | 33 | MX | VCC | MN/MX̄ = 1 |
  | 31 | RQ/GT0 | [283] | HOLD |
  | 30 | RQ/GT1 | [70] | HLDA |
  | 29 | LOCK | → U15 | WR̄ |
  | 28 | S2 | [46] | IO/M̄ |
  | 27 | S1 | [44] | DT/R̄ |
  | 26 | S0 | [48] | DEN̄ |
  | 25 | QS0 | [69] | ALE |
  | 24 | QS1 | [47] | INTĀ |

- There is no 8288. U15 turns RD̄/WR̄ + IO/M into the four command strobes.
- HOLD [283] comes from the slot bus, so a slot card can take over the bus. HLDA [70] flips the buffer directions through the XOR gates U1B, U1C and U1D.
- NMI [164] comes from the trap latch (see the NMI trap unit section). INTR [172] comes from the 8259. TEST is grounded.
- The 8284 READY input combines RAMRDY [281] from the DRAM sequencer and slot READY [280].
- Reset comes from the SW1 button ("Кн. сброс") through an RC circuit into the 8284 RES input. U3B drives INIT/ [279] to the slots.

## Address decoding (PROM based)

| Part | Type | Inputs | Outputs |
|---|---|---|---|
| U16 | 556РТ4 (256×4) | A14–A19, DT/R [44], **PPI2 PA3 [54]**, CE = IO/M | CRTMEMW/ [60], RAM SEL/ [59],[49], PROM SEL/ [45] |
| U12 | 556РТ5 (512×8) | A1–A8, IO/M, INTA | CRTIORW/, RESIOBUS/, TRAPSEL/ [58], CPVIOBUS/ [57], PIC SEL/ [53], PIT SEL/ [52], PPI1 SEL/ [51], PPI2 SEL/ [50] |

- The PROM contents set the actual memory map and port map. They are **not visible on the schematic**.
- PPI2 PA3 is an input to the memory decoder, so one bit of the "port 68h" register changes the memory map **(?)**.
- CRTMEMW/ and CRTIORW/ are open-collector outputs on the same net [60]. That net means "CPU touched the CGA region" (memory or I/O) and it feeds the NMI trap.

## ROM

- U36 is a **573РФ6 (27C64, 8 KB)**. A0–A12 come from [20–32] and CE is PROM SEL/. It is the only ROM on the board. Its location in the address space depends on U16 (presumably FE000h **(?)**).

## Interrupts and timer

- U6, **1810ВН59А (8259A)**: single chip, SP/EN tied high.
  - IR0 = PIT OUT0 [145].
  - IR1 is grounded, so there is no IBM-style keyboard IRQ1.
  - IR6 = PIT OUT1 [146]. This is the periodic keyboard-scan interrupt (see the PPIs section).
  - IR2, IR3, IR4, IR5 and IR7 come from slot INTR2–INTR5 and INTR7. The slot connector has no INTR6.
- U7, **580ВИ53 (8253)**: all three CLK inputs at 1.25 MHz.
  - G0 and G1 are tied high.
  - G2 = PPI2 PB0 [76].
  - OUT0 drives IRQ0.
  - OUT2 [56] drives the speaker and the tape output, and is read back on PPI2 PC5.
  - OUT1 [146] drives **IRQ6** (the keyboard-scan tick). G1 is tied high, so it runs freely at whatever rate the BIOS programs. DRAM refresh is done by the video fetch, not by the PIT.
- PIT clock is 1.25 MHz, not the IBM 1.193 MHz, so timing in software runs about 4.7 % fast.

## NMI trap unit (CGA emulation)

This replaces a real 6845 CRTC.

- An access to the CGA memory or I/O region pulls net [60] low. U17A combines it with the access strobe and sets the RS latch U41A/U41B, which drives **NMI** [164] high.
- On the NMI edge three '374 latches (555ИР23) capture the access:
  - U37: address A0–A7. Read at **port 28h** (STRAPL).
  - U38: A8–A13, IO/M [46] and DT/R [44] (read/write flag). Read at **port 29h** (STRAPH).
  - U39: the data byte on the bus. It is clocked by [60] OR IOWT, so trapped writes are captured. Read at **port 2Ah** (PDAT).
- U40 (555ИД7, '138) decodes ports 28h–2Fh: enabled by TRAPSEL/ and IORD, with A0 and A1 as select inputs.
- The NMI latch is reset by net [61] **(?)**, probably by reading a trap port.

The BIOS NMI handler is therefore expected to read 28h/29h/2Ah and emulate the CRTC registers, mode registers and video writes in software.

## DRAM

- 16 × **565РУ5 (64K×1)**, giving **128 KB on board**, organised as **64K × 16 bit**.
  - The low byte is U59–U67 and the high byte is U69–U77. Each chip's DI/DO pin is tied to the matching data line [61–68].
  - Shared RAS [94] and CAS [95]. WE is split into WEL [96] and WEH [99]. U31C and U31D generate them from MWL and MWH, i.e. from A0.
- CPU reads go through two latches: U63 (MRL [97]) for the low byte and U68 (MRH [98]) for the high byte. They drive the internal bus [61–68].
- The row/column mux is U26, U28, U29 and U32 (555КП12, '153), selected by HA/LA [173] and [171]. It picks from four sources:
  - CPU row and column: A1–A16. A0 only picks the byte.
  - Video row and column: from the video address counters.
  - On video fetches one DRAM address bit is tied to Vcc (U29 2C0/2C1 via R11), so the frame buffer always sits in one fixed half of the DRAM **(?)**.
  - PPI2 PA6 [93] feeds the video address mux, so it acts as a display-page select bit **(?)**.
- The sequencer runs at 15 MHz:
  1. U30 ('193 counter) steps through the cycle.
  2. U33 (155РЕ3, 32×8 PROM) decodes each step.
  3. U34 ('374) holds the outputs: RAS, HA/LA, WRG, CAS and the strobes [138], [139], [257].
- **RAM contention**: RAM SEL/ together with MRD or MWT sets U35A/U35B, which produce **RAMRDY** [281] → 8284 RDY. The CPU gets wait states until its slot in the video/CPU interleave comes round.
- Refresh is a side effect of the continuous video fetch.

## Video

No 6845. All timing is made by counters and PROMs.

- **Horizontal and vertical timing**:
  - U47A/U47B and U52A/U52B (155ИЕ19, '393) are the horizontal and vertical counters.
  - The PROMs U51 and U55 (556РТ4) decode them into HRTBL, VRTBL and the end-of-line/sync signals.
  - U58 ('374) re-times the PROM outputs into HRTC [178], VRTC [179], CNTDIS [160], HLPCNTRES [158], VIDEODIS [157] and LINE END [180].
  - **Horizontal PROM contents.** This comes from a dump labelled "D50, ред. 00". The factory D-numbering does not match the U-numbers on this schematic (D47 = U50, see the palette entry under Pixel path). The data is counter-indexed, so it is the horizontal PROM (U51), not the palette U50. One count = 16 OSC clocks = 1.0667 µs, i.e. 8 pixels in 320 mode.

    | Address | Value |
    |---|---|
    | 00–02 | 02 |
    | 03–04 | 0A |
    | 05–2A | 0E |
    | 2B | 06 |
    | 2C–2F | 02 |
    | 30–36 | 00 |
    | 37–3A | 02 |
    | 3B | 03 |
    | 3C | 02 |
    | 3D–7F | 0F |

    | Bit | Active at | Meaning |
    |---|---|---|
    | bit 3 | 03–2A (40 counts) | display enable, 320 px |
    | bit 2 | 05–2B (39 counts) | delayed display enable (fetch/shift pipeline?) |
    | bit 1 | low at 30–36 (7 counts, ≈7.5 µs) | HSYNC, active low |
    | bit 0 | 3B (3D+ never reached) | LINE END: the counter resets, so 60 counts per line |

    60 counts × 1.0667 µs = **64.0 µs → 15625 Hz line rate**. Which output pin carries which bit, and therefore which nets [150]–[155] carry HRTBL and the others, still has to be matched.
- **Video address**:
  - U20A and U21A/U21B ('393) count with U23–U25 (555ИЕ7, '193 loadable up/down counters).
  - Together they give 12 bits [80–91] plus the page bit [93].
  - CSYNC and CNTDIS gate the counting.
- **Pixel path**:
  1. Three 555ИР9 ('166) shift registers U73, U78 and U48 load 16 bits from the DRAM outputs [100–115], split into odd/even bit planes and a mono plane.
  2. U49 (531КП2, 'S153) picks the 2-bit colour index per pixel. Mode bits [79] and PPI2 PA7 [170] select the source (the 320 vs 640 modes).
  3. U50 (556РТ4) is the palette PROM:
     - A0–A1: pixel colour index.
     - A2–A7: PPI2 PA2, PA1, PA0, PA7, PA4, PA5.
     - Output: RGBI.
     - **Contents** come from a dump labelled "D47, ред. 00", so factory D47 = U50 here. The upper half (A7 = 1) equals the lower half with bit 3 set, apart from two cells noted below. Lower half:

       ```
       00: 00 01 02 03 01 01 02 03 02 01 02 03 03 01 02 03
       10: 01 04 02 03 05 01 02 03 06 01 02 03 07 01 02 03   (90: 0C 09 .. → expected 04 01)
       20: 00 00 07 02 01 01 02 03 02 02 01 01 03 03 04 01
       30: 04 04 01 02 05 05 06 03 04 04 07 01 07 07 00 01
       40: 00 05 06 07 01 05 06 07 02 05 06 07 03 05 06 07
       50: 04 05 06 07 05 05 06 07 06 05 06 07 07 05 06 07
       60: 00 00 03 03 01 01 03 02 02 02 05 01 03 03 05 04
       70: 04 04 05 03 05 05 04 02 04 04 03 01 07 07 01 04   (FF reads 09, not 0C)
       ```

     - **Output bits:** bit0 = R, bit1 = G, bit2 = B, bit3 = I. This follows from the schematic labels O1..O4 → "R" "G" "B" "I" and gives the standard CGA palettes.
     - **Address bits**, with p = CGA pixel value:

       | Address bit | Source | Meaning |
       |---|---|---|
       | A0, A1 | pixel bits, swapped | A0 = p bit 1, A1 = p bit 0 |
       | A2–A4 | port 68h bits 2, 1, 0 | background colour (bit0 = B, bit1 = G, bit2 = R, as on CGA) |
       | A5 | port 68h bit 7 | hi-res mode |
       | A6 | port 68h bit 4 | **palette select**: 0 → p1, p2, p3 = green, red, brown; 1 → cyan, magenta, white |
       | A7 | port 68h bit 5 | **intensity**: adds I to all four colours, including the background |

     - Compared with CGA 3D9h (bit 4 = intensity, bit 5 = palette), **bits 4 and 5 are swapped**. That is probably what the old "palette bug" setting in the emulator was imitating **(?)**. The setting has since been removed, because colours now come from the PROM. It's worth re-checking the [168]/[169] wiring at U50 pins 1 and 15.
     - **Evidence from real-hardware videos:** 1989 boards show the BIOS text menu in yellow on black. The 1989 BIOS writes 68h = C0h for mode 3 (hi-res and page set, bits 4 and 5 clear). With A6 = PA4 as read above, that selects table row 20h, which gives light gray or green text. The only hi-res row with black background and R+G text is row 60h, entries 62h/63h = 03. That implies A6 is driven by the **page bit, PA6**, which is set in text modes. This needs re-checking on the 1989 sheet.
     - **Hi-res tables (A5 = 1, entries 20–3F and 60–7F):**
       - Entries 0 and 1 of each group are the background; entries 2 and 3 are foreground colours chosen per background.
       - Example: background black gives white (07), background white gives black (00).
       - The palette and intensity bits change this pairing too.
       - What drives A0 in 640 mode is still to be traced (U49).
- **Outputs**:
  - **RGBI** through the U56 inverters, on DIN X6, X8 and X9.
  - **Composite**: open-collector U57 with a resistor DAC (R27, R28, R31, R32) produces the "VIDEO" signal, with "SINC" = HRTC XOR VRTC.
  - The video connectors also carry ±12 V, +5 V and SOUND.

## PPIs

The port addresses are set by U12. The emulator and the BIOS docs say PPI2 port A is at 68h.

- **PPI1, U44 (580ВВ55А), keyboard**:
  - PA0–PA7 go through inverters/OC NANDs as **RQ0–RQ7** to X5. These are the scan rows.
  - PB0–PB7 and PC0–PC3 are the **RET0–RET11** return lines on X11.
  - Together they form a bare **8 × 12 key matrix scanned by software**. There is no keyboard controller and no IRQ1. The scan is presumably run from the PIT channel 1 → IRQ6 interrupt.
  - PC6/PC7 [78], [79] appear to go to the video mode logic **(?)**.
- **PPI2, U45 (580ВВ55А), system and video control**:
  - PA0–PA2, PA4, PA5, PA7: palette PROM address (palette and colour select).
  - PA3 [54]: memory decoder input.
  - PA6 [93]: video page bit.
  - PA7 also selects the video mode.
  - PB0: PIT gate 2. PB1: speaker enable [276].
  - PC0 [277] is tied to the video counters, likely a retrace status bit **(?)**. PC3 = VIDEODIS [157]. PC4 [278] is probably tape in **(?)**. PC5 = PIT OUT2 [56].

## Sound and tape

- **Speaker GD1**: U3D (155ЛА13, OC NAND) combines PB1 with the buffered OUT2, i.e. the IBM-style gate PB1 AND OUT2.
- **Tape out**: OUT2 → U42D → RC network (C81, R21, R24, C83, R25) → X7.A.
- **Tape in**: X7.B → C80 → U42A, U42B and U42C (561ЛН2, CMOS inverters biased linear by R17 and R19 as a comparator) → [270] → U3A. It is read back through PPI2 port C **(?)**.

## Expansion bus (X1–X4, СНП59-64, 64 pins, 4 slots)

This is **not ISA**. It uses 8288-style signal names:

- 8-bit data DAT0–7 and address ADDR0–ADDR13 (hex numbering, i.e. A0–A19)
- MRDC/, MWTC/, IORC/, IOWC/
- ALE/, DT/R, DEN/, IO/M, OSC, PCLK/2
- INIT/, AUXRESET/, HOLD, READY, RAMRDY, EXBDSEL/
- INTR2–INTR7
- ±12 V and +5 V

The floppy (B504), XT-IDE and cartridge cards plug in here.

## To validate against the emulator

1. CPU at 5 MHz, PIT at 1.25 MHz (not 1.193 MHz).
2. Trap ports 28h/29h/2Ah: what gets latched, which accesses raise NMI, and how NMI is cleared.
3. Which memory and I/O ranges trigger the trap (CRTMEMW/, CRTIORW/; PROM U12/U16 contents).
4. 128 KB on-board RAM as 64K×16. Where the frame buffer sits physically, and how PA6 (page) and PA3 (memory map) act.
5. RAM contention model: the CPU waits for its slot in the 15 MHz sequencer (U30/U33). Compare with the "Simulate RAM contention" commit.
6. Palette: replace the emulator's `U50ROM` (which holds the D50 horizontal-timing dump) with the D47 data, map the output bits R,G,B,I → CGA index, and check the port 68h bit 4/5 swap. Done for rev. 1991, see below. 640-mode A0 source ([79], U49).
7. Keyboard as an 8×12 matrix through PPI1, with no IRQ1, scanned from the PIT ch1 → IRQ6 interrupt. Check the ch1 rate the BIOS programs and how the emulator feeds keys.
8. Speaker = PB1 AND OUT2, OUT2 readable on PC5, tape in/out bits on PPI2 port C.
9. PIC: IRQ0 = PIT ch0, IRQ1 grounded, IRQ6 = PIT ch1, IRQ2–5 and IRQ7 from slots.
10. Horizontal timing from the PROM dump: 60 counts/line (64 µs), 40 counts visible (320 px), HSYNC at counts 48–54. Compare with the emulator's line timing and its retrace status bit.

## Rev. 1991 board (sheets "ИНВ. 46935"): palette

The rev. 1991 board is the emulator's main target. It uses factory D-numbers. The palette PROM is D74 (556РТ4А), and its outputs are latched by D80 (1533ТМ8).

- **PPI2 (D72) port A** is labelled on the sheet:

  | Bit | Signal |
  |---|---|
  | PA0 | B |
  | PA1 | G |
  | PA2 | R |
  | PA3 | NMIDIS |
  | PA4 | BACKI |
  | PA5 | PALET |
  | PA6 | DISPG (display page) |
  | PA7 | HIRS |

- **D74 address pins:**

  | PROM pin | Source |
  |---|---|
  | A0, A1 | pixel colour bits, via D79 and D69 |
  | A2 | R (PA2) |
  | A3 | G (PA1) |
  | A4 | B (PA0) |
  | A5 | HIRS (PA7) |
  | A6 | BACKI (PA4) |
  | A7 | PALET (PA5) |

  This matches the mapping in `GetColor`.

- **D74 outputs are active low.** They are named PR/, PG/, PB/, PI/ and have 680 Ω pull-ups.
  - D80 latches them on OSC and provides both polarities.
  - On the video sheet, CR/, CG/, CB/, CI/ go through inverters (D81) to the R, G, B, I pins of the "SINXR" connector.
  - CR, CG, CB, CI drive the emitter followers VT3–VT6 on the "RGB" connector.
  - So the PROM data is the inverted RGBI value. Bit 0 = R, bit 1 = G, bit 2 = B, bit 3 = I, after inversion.
- **Decoded PROM, after inversion:**
  - PALET = 0: green, red, brown.
  - PALET = 1: cyan, magenta, light gray.
  - BACKI = 1 sets I on all four entries, including the background. With a black background you get dark gray plus bright colours, and white for pixel 3.
  - Hi-res (HIRS = 1): the foreground is light gray when BACKI = 0. When BACKI = 1 it is white on a background of (bg + 8).
- **Consequence:** white needs PA4 = 1, and on this hardware that also lifts the background to dark gray. Whether games show white or light gray depends on what the BIOS NMI handler writes to port 68h bit 4 when a program sets the CGA colour-select register (3D9h).

## Rev. 1991 board: "text mode", COLEN and D7EN

The hardware has no text mode. The BIOS's text mode 3 is 640-pixel graphics plus two control bits on **PPI D31 port C**. That is the PPI whose port B and the low half of port C read the key columns, i.e. BIOS port **6Ah**.

| D31 pin | Bit in 6Ah | Signal | Function |
|---|---|---|---|
| PC4 | 4 | VEN | video enable (BIOS writes 10h at power-on) |
| PC6 | 6 | COLEN | use bit 7 of each byte as a colour attribute |
| PC7 | 7 | D7EN | show bit 7 of each byte as a pixel |

The BIOS writes **80h** to 6Ah for graphics modes (D7EN = 1, COLEN = 0) and **40h** for mode 3 (COLEN = 1, D7EN = 0).

**Pixel path** (sheet 7, "ИНВ. 46935 05"):

1. **D63 and D68 (1533ИР9, '165)** load a 16-bit word from the two RAM banks. D68 takes the even bits (D0–D6 of the H and L bytes). D63 takes the odd bits. The '165 shifts input H out first, so pixels come out with the L byte first and bit 7 first.
2. **D7 is gated.** D63's inputs D and H, which would carry D7H and D7L, are the only ones without a direct label. They come from the AND gates D1A = D7H·D7EN and D1B = D7L·D7EN. With D7EN = 0, bit 7 of every byte is forced to 0, so it always shows as background.
3. **D73 (1533ИР9)** is the attribute shifter. Inputs A–D are all D7H and E–H are all D7L, so its output holds bit 7 of the current byte for that byte's 8 pixels in 640 mode.
4. **D1C** = COLEN · D73 output. This is the attribute.
5. **D79 (1533КП12, '153 mux)** is selected by HIRS and the pixel phase:
   - HIRS = 0 (320 mode): the outputs C0 and C1 are the two bits of the pixel (odd shifter, even shifter). The attribute is not used.
   - HIRS = 1 (640 mode): one output alternates between the odd and even shifters, giving one bit per pixel. The other output is the attribute from D1C.
6. **D69** latches C0 and C1 into the palette PROM D74. From the PROM contents, in hi-res mode **A1 = pixel** and **A0 = attribute**. The 320-mode pixel bits arrive swapped, which matches the swap in `GetColor`.

**Resulting colours.** These come from the D74 hi-res entries after inversion. PALET has no effect in hi-res mode.

| Pixel | Attribute (COLEN · D7) | BACKI = 0 | BACKI = 1 |
|---|---|---|---|
| 0 | any | background (68h bits 0–2) | background + I |
| 1 | 0 | light gray | white |
| 1 | 1 | cyan | bright cyan |

**Text mode 3** (COLEN = 1, D7EN = 0) therefore draws the first pixel of each byte as background, then 7 glyph pixels from bits 6..0. Their colour is cyan if bit 7 is set and light gray otherwise, and both become bright when BACKI is set. The emulator's text-mode special case (`vmText80`) approximates this, but it always uses white/bright cyan and ignores BACKI.

**Port mismatch to resolve.** Going by the PPI control words the BIOS writes (63h = 89h, 6Bh = 83h):
- D31 sits at **68h–6Bh**: port A out, port B in, port C high half out and low half in.
- D72 sits at **60h–63h**: port B drives the speaker, port C reads tape in and PIT ch2.

But on the sheets, D31 port A drives the **keyboard rows** and D72 port A carries the **video bits** (B, G, R, NMIDIS, BACKI, PALET, DISPG, HIRS). The BIOS does the opposite: it writes the video bits to 68h and the rows to 60h. Either the two port A buses are cross-wired off-sheet, or one of the readings is wrong.

**Decision:** where the sheets and the BIOS disagree, the BIOS wins. The emulator keeps the video bits at 68h, the keyboard rows at 60h and COLEN/D7EN at 6Ah.

**Emulator model** (`videocontroller.pas`):
- There are two modes, selected by 68h bit 7 (HIRS). There is no separate text mode.
- 68h bit 6 selects the displayed bank (B800 or BC00) in every mode.
- When D7EN = 0, bit 7 of each byte is masked off.
- In 640 mode, attribute = COLEN · bit 7. It feeds PROM A0, and the pixel feeds A1.
- VEN is not modelled: the BIOS leaves it at 0 after set-mode.
- The 6Ah register starts at C0h, which models an unprogrammed PPI whose inputs float high. This lets ROMs that never write 6Ah, such as the demo ROM, show bit 7.

## Rev. 1991 board: composite VIDEO luminance

Read from the output sheet (D82, VT2) and simulated with a piecewise-linear model. The colours below are computed, not measured.

**Network:**
- Each colour node is a D82 open-collector inverter output (CR/, CG/, CB/ in) with a pull-up:

  | Colour | Pull-up |
  |---|---|
  | R | R72 6.8K |
  | G | R75 3.6K |
  | B | R76 3.6K |

- Each colour node drives the summing node through a diode (VD8, VD9, VD10, diode-OR).
- The summing node has R78 2.4K to VCC, R79 620 Ω to ground, and R81 200 Ω to the SYNC open-collector output. It feeds the VT2 emitter follower, which drives 75 Ω.
- Intensity (R80 200 Ω pull-up) reaches the colour nodes **only** through 5.1K + diode (R67/VD5, R73/VD6, R77/VD7). It raises colours that are on and **cannot lift the output by itself**.
- The topology assumes the wire crossings at the pull-up and diode verticals are junctions. The scan has no clear dots there.

**Levels (normalised, black 0, white 1):**

| Colour | HW | Colour | HW |
|---|---|---|---|
| black | 0.00 | dark gray | **0.00** |
| red | 0.18 | bright red | 0.33 |
| green | 0.33 | bright green | 0.46 |
| brown | 0.47 | yellow | 0.70 |
| blue | 0.33 | bright blue | 0.46 |
| magenta | 0.47 | bright magenta | 0.70 |
| cyan | 0.60 | bright cyan | 0.80 |
| light gray | 0.72 | white | 1.00 |

Blue weighs the same as green: both have 3.6K pull-ups. Red weighs about half as much. Dark gray is identical to black.
