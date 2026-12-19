# CAD Tools for AutoCAD

Five standalone AutoLISP routines for civil and structural drafting in Windows desktop AutoCAD. Start with a blank drawing and try the examples below.

![Illustrated tile grid and circular chamber plan and section](examples.svg)

*Illustrations of expected geometry. Joint widths are exaggerated for clarity. These are calculated examples, not AutoCAD screenshots.*

## Load one tool

1. Download the desired LSP file using GitHub's **Download raw file** button, or use **Code → Download ZIP** and extract the archive.
2. Review the code and save it in a trusted folder. Keep AutoCAD's security settings enabled.
3. Open a disposable drawing in full AutoCAD for Windows with Visual LISP and ActiveX. Use the Model tab, World UCS, top view and millimetres.
4. Run `APPLOAD`, select the LSP file, click **Load**, then close the dialog. Enter the command below without the file extension. Dialog definitions are embedded.

| File | Command | What to do |
| --- | --- | --- |
| [MHGEN.lsp](MHGEN.lsp) | `MHGEN` | Choose Circular or Rectangular, enter chamber and slab sizes, then pick the plan centre. The section appears to the right. |
| [RECTCOORD_CLOCKWISE.lsp](RECTCOORD_CLOCKWISE.lsp) | `RECTCOORDCW` | Select convex four-sided outlines, press Enter and pick the table location. Check the red bubbles against the WCS X/Y table. |
| [TILEGEN.lsp](TILEGEN.lsp) | `TILEGEN` | Select a simple closed straight-edged lightweight polyline when prompted. Set the grid and entrance preference. Check full tiles in orange and cuts in yellow. |
| [STAIRGEN.lsp](STAIRGEN.lsp) | `STAIRGEN` | Choose a layout, enter floor levels and step sizes, then pick the lower-left plan corner for a plan and unfolded section. |
| [BEAMGEN_PRO.lsp](BEAMGEN_PRO.lsp) | `BEAMGEN` | Load a demo, review the span, supports, link zones and bar rows, then pick the outer-left soffit point. Inspect the elevation and bar bending schedule. |

## Reproduce the examples

| Command | Input | Expected check |
| --- | --- | --- |
| `MHGEN` | Accept circular defaults, including 1200 clear diameter and 2000 clear height | Outer diameter 1600, base diameter 1800, overall height 2450. Approximate concrete volume 2.741 m³ before pipe penetrations. |
| `RECTCOORDCW` | Draw a rectangle from 0,0 to 100,60 | Four data rows. X values are 0 and 100. Y values are 0 and 60. Check for warnings about unplaced bubbles. |
| `TILEGENTEST` | Run the built-in rectangle case with a fixed corner origin, 600 × 600 tiles and 2 mm joints | 12 full tiles and 8 cuts in 3000 × 2400. Last column 592, last row 594. Covered area 7,162,848 mm². Automatic grid selection can give different counts. |
| `STAIRGEN` | Dog-leg stair, levels 0 and 3300, max rise 165, going 300, automatic split | 20 risers at 165, split 10 per flight. |
| `BEAMGENTEST` | Run the built-in sample checks | The single-span demo has 36 link stations including shared zone boundaries counted once. The command also checks the three-span inputs. |

## Review before use

- These are drafting prototypes. The sources passed static delimiter checks. AutoCAD execution and plotting remain unverified.
- TILEGEN defaults to a 150 mm minimum cut. Its width and height check can miss narrow local features. Inspect irregular cuts. The tool can recolour boundaries and create the S-DIM-25 dimension style. Use `TILEGENPAIR` for paired outlines.
- MHGEN omits pipe openings. STAIRGEN provides schematic geometry. BEAMGEN marks missing cutting lengths as **HOLD** and excludes unknown masses from the subtotal. Demo bars are illustrative. Obtain independent engineering review before construction or fabrication.
- Save CSV exports to new filenames. Check dimensions, units and layers before copying any result into working drawings.

## Report a problem

Open an issue with your AutoCAD version, command, input dimensions, expected result and actual command-line message. Use a small synthetic drawing and remove confidential project details.
