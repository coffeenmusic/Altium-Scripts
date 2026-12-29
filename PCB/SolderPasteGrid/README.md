# Solder Paste Mask Grid script
## aka: Paste Mask Lattice, Paste Mask Hatch Grid
Creates a Footprint's Paste Mask as a Grid instead of just matching the pad size w/ expansion setting
1. In the PcbLib's Footprint, select the footprint's center pad. It must be on the Top Layer and at the footprint's origin.
2. Run `RunSolderPasteGrid`.
3. Choose a mode and change the settings, or use the defaults. The preview and the result update as you type.
4. Click **Create Grid**.

To change a grid later, undo it or delete its blocks first. The script doesn't remove blocks from an earlier run.

## Modes
- **Manual**: Makes square blocks. It starts at the minimum block size and grows the blocks in 5 mil steps until the grid reaches the minimum coverage.
- **Automatic**: Needs only the coverage and the minimum gap. It splits the paste into as many blocks as fit, which gives flux the most paths to outgas. The coverage is exactly what you enter, and the gap is the same everywhere. Blocks can be slightly rectangular, and are never smaller than 16 mil on a side so that the paste releases from stencils up to 6 mil thick (area ratio of at least 0.66).

## Settings
- **Coverage**: Paste mask area as a % of the pad's area. In manual mode this is a minimum.
- **Minimum gap**: Minimum distance between blocks in mils.
- **Minimum block size**: Smallest block in mils, where size = width = height. Manual mode only.
- **Include gap around pad edge**: On, the outer blocks stay a gap away from the pad's edge. Off, they go right up to the edge, so on a pad with rounded corners the corner blocks stick out slightly.

## Example
![Example](https://github.com/coffeenmusic/Altium_PasteMaskGrid_Creator/blob/main/example.png)