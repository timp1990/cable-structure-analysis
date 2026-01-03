# CABLE Structure Analysis

Geometric nonlinear analysis software for cable/tension structures using the Newton-Raphson method. Originally developed in FORTRAN-77 (February 1994), now updated to run on modern Windows systems with a Python GUI.

## Quick Start

### Option 1: GUI (Recommended)
Double-click **`Launch_CABLE_GUI.bat`** to open the graphical interface.

### Option 2: Command Line
```
cd TWOD
CABLE2_new.exe
```
Enter input filename when prompted (e.g., `CB21IN`), then output filename.

---

## Programs Included

| Program | Description | Location |
|---------|-------------|----------|
| CABLE2_new.exe | 2D cable structure analysis | `TWOD/` |
| CABLE3_new.exe | 3D cable structure analysis | `THREED/` |
| cable_gui.py | Analysis GUI | Root folder |
| cable_input_editor.py | Input file editor GUI | Root folder |

---

## GUI Applications

### Analysis GUI
**Launch:** `Launch_CABLE_GUI.bat` or `python cable_gui.py`

Features:
- Select 2D or 3D analysis
- Browse for input/output files
- Run analysis with one click
- View results in the application

### Input File Editor
**Launch:** `Launch_Input_Editor.bat` or `python cable_input_editor.py`

Features:
- Create new input files with guided tables
- Open and edit existing input files
- Support for both 2D and 3D structures
- Automatic file format handling

---

## Input File Format

Input files are plain text with the following structure:

### Header Line
```
NJ  NM  NLJ  NSJ
```
- NJ = Number of joints
- NM = Number of members
- NLJ = Number of loaded joints
- NSJ = Number of support joints

### Joint Coordinates (NJ lines)
```
X  Y        (for 2D)
X  Y  Z     (for 3D)
```

### Member Data (NM lines)
```
Node1  Node2  EA
```
- Node1, Node2 = Joint numbers at each end
- EA = Axial stiffness (Elastic modulus × Cross-sectional area)

### Loads (2 lines per loaded joint)
```
JointNumber
FX  FY        (for 2D)
FX  FY  FZ    (for 3D)
```

### Supports (2 lines per support joint)
```
JointNumber
RX  RY        (for 2D)
RX  RY  RZ    (for 3D)
```
- 1 = Fixed (restrained)
- 0 = Free

### Pretension Forces (NM lines)
```
P0
```
One value per member (initial tension, use 0 for unstressed cables)

---

## Example Files

### 2D Examples (in `TWOD/` folder)
| Input | Output | Description |
|-------|--------|-------------|
| CB21IN | OUT21 | Cable truss example |
| CB22IN | OUT22 | Cable truss variant |
| CB23IN | OUT23 | Cable truss with point loads |

### 3D Examples (in `THREED/` folder)
| Input | Output | Description |
|-------|--------|-------------|
| CB31IN | OUT31 | Hypar roof structure (85 nodes, 144 members) |
| CB32IN | OUT32 | Hypar roof variant |
| CB33IN | OUT33 | Hypar with single point load |
| CB34IN | OUT34 | Hypar with central point load |

---

## Requirements

- **Windows** (64-bit)
- **Python 3.x** with tkinter (for GUI applications)
- No additional Python packages required

### For Recompiling from Source
- MSYS2 with gfortran (`pacman -S mingw-w64-x86_64-gcc-fortran`)
- Compile with: `gfortran -std=legacy CABLE2.FOR -o CABLE2_new.exe`

---

## Technical Details

### Analysis Method
- Newton-Raphson iteration for geometric nonlinearity
- Handles large displacements in cable structures
- Automatic detection and handling of slack (zero-tension) members
- Gauss elimination with partial pivoting for equation solving

### Applications
- Cable-stayed bridges
- Suspended roofs
- Hyperbolic paraboloid (hypar) structures
- Cable trusses
- Tension membrane structures

### Output Includes
- Joint displacements (final coordinates)
- Member forces (tension)
- Change in pretension for each member
- Convergence information

---

## File Structure

```
TensionStructures/
├── README.md                    # This file
├── README                       # Original 1994 documentation
├── cable_gui.py                 # Analysis GUI application
├── cable_input_editor.py        # Input file editor GUI
├── Launch_CABLE_GUI.bat         # Launcher for analysis GUI
├── Launch_Input_Editor.bat      # Launcher for input editor
│
├── TWOD/                        # 2D Analysis
│   ├── CABLE2.FOR              # Original FORTRAN source
│   ├── CABLE2.EXE              # Original DOS executable (won't run)
│   ├── CABLE2_new.exe          # Recompiled Windows executable
│   ├── CB21IN, CB22IN, CB23IN  # Example input files
│   └── OUT21, OUT22, OUT23     # Example output files
│
└── THREED/                      # 3D Analysis
    ├── CABLE3.FOR              # Original FORTRAN source
    ├── CABLE3.EXE              # Original DOS executable (won't run)
    ├── CABLE3_new.exe          # Recompiled Windows executable
    ├── CB31IN - CB34IN         # Example input files
    └── OUT31 - OUT34           # Example output files
```

---

## Troubleshooting

### "Program not found" error
Make sure you're running from the TensionStructures folder and the `*_new.exe` files exist.

### GUI doesn't launch
Ensure Python 3.x is installed and in your PATH. Test with: `python --version`

### Analysis doesn't converge
- Check that all joints are properly connected
- Verify boundary conditions (need enough supports to prevent rigid body motion)
- Try adjusting pretension values
- Check for very small or zero EA values

### Results don't match expected
- Verify units are consistent (all forces in same units, all lengths in same units)
- Check joint numbering (starts at 1, not 0)
- Ensure member connectivity is correct

---

## Original Authors

This software was originally developed in February 1994 for academic research in cable structure analysis. The FORTRAN source code has been preserved and recompiled for modern systems.

---

## License

This software is provided as-is for educational and research purposes.
