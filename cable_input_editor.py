"""
CABLE Input File Editor
A graphical interface for creating and editing input files
for CABLE2 (2D) and CABLE3 (3D) cable structure analysis programs.
"""

import tkinter as tk
from tkinter import ttk, filedialog, messagebox
import os


class TableEditor(ttk.Frame):
    """A simple table editor widget with add/delete row functionality"""

    def __init__(self, parent, columns, column_widths=None, **kwargs):
        super().__init__(parent, **kwargs)
        self.columns = columns
        self.entries = []

        # Header
        for col_idx, col_name in enumerate(columns):
            width = column_widths[col_idx] if column_widths else 12
            lbl = ttk.Label(self, text=col_name, font=("Helvetica", 9, "bold"), width=width)
            lbl.grid(row=0, column=col_idx, padx=2, pady=2)

        # Scrollable frame for data rows
        self.canvas = tk.Canvas(self, height=200)
        self.scrollbar = ttk.Scrollbar(self, orient="vertical", command=self.canvas.yview)
        self.scrollable_frame = ttk.Frame(self.canvas)

        self.scrollable_frame.bind(
            "<Configure>",
            lambda e: self.canvas.configure(scrollregion=self.canvas.bbox("all"))
        )

        self.canvas.create_window((0, 0), window=self.scrollable_frame, anchor="nw")
        self.canvas.configure(yscrollcommand=self.scrollbar.set)

        self.canvas.grid(row=1, column=0, columnspan=len(columns), sticky="nsew")
        self.scrollbar.grid(row=1, column=len(columns), sticky="ns")

        # Buttons
        btn_frame = ttk.Frame(self)
        btn_frame.grid(row=2, column=0, columnspan=len(columns) + 1, pady=5)
        ttk.Button(btn_frame, text="Add Row", command=self.add_row).pack(side="left", padx=5)
        ttk.Button(btn_frame, text="Delete Last Row", command=self.delete_row).pack(side="left", padx=5)

        self.columnconfigure(0, weight=1)
        self.rowconfigure(1, weight=1)

    def add_row(self, values=None):
        """Add a new row to the table"""
        row_idx = len(self.entries)
        row_entries = []

        for col_idx in range(len(self.columns)):
            entry = ttk.Entry(self.scrollable_frame, width=12)
            entry.grid(row=row_idx, column=col_idx, padx=2, pady=1)
            if values and col_idx < len(values):
                entry.insert(0, str(values[col_idx]))
            row_entries.append(entry)

        self.entries.append(row_entries)

    def delete_row(self):
        """Delete the last row"""
        if self.entries:
            row = self.entries.pop()
            for entry in row:
                entry.destroy()

    def clear(self):
        """Clear all rows"""
        while self.entries:
            self.delete_row()

    def get_data(self):
        """Get all data from the table as a list of lists"""
        data = []
        for row in self.entries:
            row_data = [entry.get().strip() for entry in row]
            data.append(row_data)
        return data

    def set_rows(self, count):
        """Set a specific number of rows"""
        self.clear()
        for _ in range(count):
            self.add_row()


class CableInputEditor:
    def __init__(self, root):
        self.root = root
        self.root.title("CABLE Input File Editor")
        self.root.geometry("900x700")
        self.root.minsize(800, 600)

        self.base_dir = os.path.dirname(os.path.abspath(__file__))
        self.is_3d = tk.BooleanVar(value=False)
        self.current_file = None

        self.create_widgets()

    def create_widgets(self):
        # Main container with notebook for tabs
        main_frame = ttk.Frame(self.root, padding="10")
        main_frame.pack(fill="both", expand=True)

        # Top controls
        top_frame = ttk.Frame(main_frame)
        top_frame.pack(fill="x", pady=(0, 10))

        ttk.Label(top_frame, text="CABLE Input File Editor",
                  font=("Helvetica", 14, "bold")).pack(side="left")

        # 2D/3D toggle
        mode_frame = ttk.Frame(top_frame)
        mode_frame.pack(side="right")
        ttk.Label(mode_frame, text="Mode:").pack(side="left", padx=(0, 5))
        ttk.Radiobutton(mode_frame, text="2D", variable=self.is_3d,
                        value=False, command=self.on_mode_change).pack(side="left")
        ttk.Radiobutton(mode_frame, text="3D", variable=self.is_3d,
                        value=True, command=self.on_mode_change).pack(side="left")

        # File buttons
        file_frame = ttk.Frame(main_frame)
        file_frame.pack(fill="x", pady=(0, 10))
        ttk.Button(file_frame, text="New", command=self.new_file).pack(side="left", padx=5)
        ttk.Button(file_frame, text="Open", command=self.open_file).pack(side="left", padx=5)
        ttk.Button(file_frame, text="Save", command=self.save_file).pack(side="left", padx=5)
        ttk.Button(file_frame, text="Save As", command=self.save_file_as).pack(side="left", padx=5)

        self.file_label = ttk.Label(file_frame, text="(New file)")
        self.file_label.pack(side="left", padx=20)

        # Notebook with tabs
        self.notebook = ttk.Notebook(main_frame)
        self.notebook.pack(fill="both", expand=True)

        # Tab 1: Structure Info
        self.create_info_tab()

        # Tab 2: Joints
        self.create_joints_tab()

        # Tab 3: Members
        self.create_members_tab()

        # Tab 4: Loads
        self.create_loads_tab()

        # Tab 5: Supports
        self.create_supports_tab()

        # Tab 6: Pretension
        self.create_pretension_tab()

    def create_info_tab(self):
        """Create the structure info tab"""
        tab = ttk.Frame(self.notebook, padding="10")
        self.notebook.add(tab, text="1. Structure Info")

        info_text = """
This editor helps you create input files for CABLE structure analysis.

Fill in each tab in order:
  1. Structure Info - Define the size of your structure
  2. Joints - Enter X, Y (and Z for 3D) coordinates for each joint
  3. Members - Define which joints are connected and their stiffness (EA)
  4. Loads - Apply forces to specific joints
  5. Supports - Define which joints are fixed (boundary conditions)
  6. Pretension - Set initial tension in each cable member

Tips:
  - Joint and member numbering starts at 1
  - EA = Elastic modulus × Cross-sectional area (axial stiffness)
  - For supports: 1 = fixed, 0 = free
  - Pretension values can be 0 for unstressed cables
"""
        ttk.Label(tab, text=info_text, justify="left").pack(anchor="w")

        # Structure size inputs
        size_frame = ttk.LabelFrame(tab, text="Structure Size", padding="10")
        size_frame.pack(fill="x", pady=20)

        row = ttk.Frame(size_frame)
        row.pack(fill="x", pady=5)

        ttk.Label(row, text="Number of Joints:").pack(side="left")
        self.num_joints = ttk.Entry(row, width=10)
        self.num_joints.pack(side="left", padx=10)
        self.num_joints.insert(0, "4")

        ttk.Label(row, text="Number of Members:").pack(side="left", padx=(20, 0))
        self.num_members = ttk.Entry(row, width=10)
        self.num_members.pack(side="left", padx=10)
        self.num_members.insert(0, "4")

        row2 = ttk.Frame(size_frame)
        row2.pack(fill="x", pady=5)

        ttk.Label(row2, text="Number of Loaded Joints:").pack(side="left")
        self.num_loaded = ttk.Entry(row2, width=10)
        self.num_loaded.pack(side="left", padx=10)
        self.num_loaded.insert(0, "1")

        ttk.Label(row2, text="Number of Support Joints:").pack(side="left", padx=(20, 0))
        self.num_supports = ttk.Entry(row2, width=10)
        self.num_supports.pack(side="left", padx=10)
        self.num_supports.insert(0, "2")

        ttk.Button(size_frame, text="Initialize Tables",
                   command=self.initialize_tables).pack(pady=10)

    def create_joints_tab(self):
        """Create the joints tab"""
        tab = ttk.Frame(self.notebook, padding="10")
        self.notebook.add(tab, text="2. Joints")

        ttk.Label(tab, text="Enter coordinates for each joint:").pack(anchor="w")

        self.joints_table = TableEditor(tab, ["Joint #", "X", "Y", "Z"])
        self.joints_table.pack(fill="both", expand=True, pady=10)

    def create_members_tab(self):
        """Create the members tab"""
        tab = ttk.Frame(self.notebook, padding="10")
        self.notebook.add(tab, text="3. Members")

        ttk.Label(tab, text="Define member connectivity and stiffness (EA):").pack(anchor="w")
        ttk.Label(tab, text="Node 1 and Node 2 are the joint numbers at each end of the member.",
                  font=("Helvetica", 9)).pack(anchor="w")

        self.members_table = TableEditor(tab, ["Member #", "Node 1", "Node 2", "EA"])
        self.members_table.pack(fill="both", expand=True, pady=10)

    def create_loads_tab(self):
        """Create the loads tab"""
        tab = ttk.Frame(self.notebook, padding="10")
        self.notebook.add(tab, text="4. Loads")

        ttk.Label(tab, text="Apply forces to joints (use negative for downward/leftward):").pack(anchor="w")

        self.loads_table = TableEditor(tab, ["Joint #", "FX", "FY", "FZ"])
        self.loads_table.pack(fill="both", expand=True, pady=10)

    def create_supports_tab(self):
        """Create the supports tab"""
        tab = ttk.Frame(self.notebook, padding="10")
        self.notebook.add(tab, text="5. Supports")

        ttk.Label(tab, text="Define boundary conditions (1 = fixed, 0 = free):").pack(anchor="w")

        self.supports_table = TableEditor(tab, ["Joint #", "X-Fixed", "Y-Fixed", "Z-Fixed"])
        self.supports_table.pack(fill="both", expand=True, pady=10)

    def create_pretension_tab(self):
        """Create the pretension tab"""
        tab = ttk.Frame(self.notebook, padding="10")
        self.notebook.add(tab, text="6. Pretension")

        ttk.Label(tab, text="Set initial pretension force in each member:").pack(anchor="w")
        ttk.Label(tab, text="Use 0 for unstressed cables.",
                  font=("Helvetica", 9)).pack(anchor="w")

        self.pretension_table = TableEditor(tab, ["Member #", "Pretension (P0)"])
        self.pretension_table.pack(fill="both", expand=True, pady=10)

    def on_mode_change(self):
        """Handle 2D/3D mode change"""
        # Tables will be updated when initialized
        pass

    def initialize_tables(self):
        """Initialize all tables with the specified number of rows"""
        try:
            nj = int(self.num_joints.get())
            nm = int(self.num_members.get())
            nlj = int(self.num_loaded.get())
            nsj = int(self.num_supports.get())
        except ValueError:
            messagebox.showerror("Error", "Please enter valid numbers.")
            return

        # Initialize joints table
        self.joints_table.clear()
        for i in range(nj):
            self.joints_table.add_row([i + 1, "", "", ""])

        # Initialize members table
        self.members_table.clear()
        for i in range(nm):
            self.members_table.add_row([i + 1, "", "", ""])

        # Initialize loads table
        self.loads_table.clear()
        for i in range(nlj):
            self.loads_table.add_row(["", "", "", ""])

        # Initialize supports table
        self.supports_table.clear()
        for i in range(nsj):
            self.supports_table.add_row(["", "1", "1", "1" if self.is_3d.get() else ""])

        # Initialize pretension table
        self.pretension_table.clear()
        for i in range(nm):
            self.pretension_table.add_row([i + 1, "0"])

        messagebox.showinfo("Success", f"Tables initialized with {nj} joints, {nm} members, {nlj} loads, {nsj} supports.")

    def new_file(self):
        """Start a new file"""
        self.current_file = None
        self.file_label.config(text="(New file)")
        self.num_joints.delete(0, tk.END)
        self.num_joints.insert(0, "4")
        self.num_members.delete(0, tk.END)
        self.num_members.insert(0, "4")
        self.num_loaded.delete(0, tk.END)
        self.num_loaded.insert(0, "1")
        self.num_supports.delete(0, tk.END)
        self.num_supports.insert(0, "2")

        self.joints_table.clear()
        self.members_table.clear()
        self.loads_table.clear()
        self.supports_table.clear()
        self.pretension_table.clear()

    def open_file(self):
        """Open an existing input file"""
        initial_dir = os.path.join(self.base_dir, "TWOD" if not self.is_3d.get() else "THREED")
        filename = filedialog.askopenfilename(
            title="Open Input File",
            initialdir=initial_dir,
            filetypes=[("Input files", "*IN"), ("All files", "*.*")]
        )
        if filename:
            self.load_file(filename)

    def load_file(self, filename):
        """Load an input file"""
        try:
            with open(filename, 'r') as f:
                lines = [line.strip() for line in f.readlines() if line.strip()]

            # Parse header
            header = lines[0].split()
            nj = int(header[0])
            nm = int(header[1])
            nlj = int(header[2])
            nsj = int(header[3])

            # Detect 2D vs 3D by checking joint coordinates
            joint_line = lines[1].split()
            is_3d = len(joint_line) >= 3

            self.is_3d.set(is_3d)
            self.num_joints.delete(0, tk.END)
            self.num_joints.insert(0, str(nj))
            self.num_members.delete(0, tk.END)
            self.num_members.insert(0, str(nm))
            self.num_loaded.delete(0, tk.END)
            self.num_loaded.insert(0, str(nlj))
            self.num_supports.delete(0, tk.END)
            self.num_supports.insert(0, str(nsj))

            idx = 1

            # Parse joints
            self.joints_table.clear()
            for i in range(nj):
                coords = lines[idx].split()
                if is_3d:
                    self.joints_table.add_row([i + 1, coords[0], coords[1], coords[2] if len(coords) > 2 else "0"])
                else:
                    self.joints_table.add_row([i + 1, coords[0], coords[1], ""])
                idx += 1

            # Parse members
            self.members_table.clear()
            for i in range(nm):
                parts = lines[idx].split()
                self.members_table.add_row([i + 1, parts[0], parts[1], parts[2]])
                idx += 1

            # Parse loads (2 lines per loaded joint)
            self.loads_table.clear()
            for i in range(nlj):
                joint_num = lines[idx].strip()
                idx += 1
                forces = lines[idx].split()
                idx += 1
                if is_3d:
                    self.loads_table.add_row([joint_num, forces[0], forces[1], forces[2] if len(forces) > 2 else "0"])
                else:
                    self.loads_table.add_row([joint_num, forces[0], forces[1], ""])

            # Parse supports (2 lines per support joint)
            self.supports_table.clear()
            for i in range(nsj):
                joint_num = lines[idx].strip()
                idx += 1
                restraints = lines[idx].split()
                idx += 1
                if is_3d:
                    self.supports_table.add_row([joint_num, restraints[0], restraints[1], restraints[2] if len(restraints) > 2 else "1"])
                else:
                    self.supports_table.add_row([joint_num, restraints[0], restraints[1], ""])

            # Parse pretension
            self.pretension_table.clear()
            for i in range(nm):
                if idx < len(lines):
                    self.pretension_table.add_row([i + 1, lines[idx].strip()])
                    idx += 1
                else:
                    self.pretension_table.add_row([i + 1, "0"])

            self.current_file = filename
            self.file_label.config(text=os.path.basename(filename))
            messagebox.showinfo("Success", f"Loaded: {filename}")

        except Exception as e:
            messagebox.showerror("Error", f"Could not load file:\n{e}")

    def save_file(self):
        """Save to current file or prompt for new filename"""
        if self.current_file:
            self.write_file(self.current_file)
        else:
            self.save_file_as()

    def save_file_as(self):
        """Save to a new file"""
        initial_dir = os.path.join(self.base_dir, "TWOD" if not self.is_3d.get() else "THREED")
        filename = filedialog.asksaveasfilename(
            title="Save Input File",
            initialdir=initial_dir,
            defaultextension="",
            filetypes=[("Input files", "*IN"), ("All files", "*.*")]
        )
        if filename:
            self.write_file(filename)
            self.current_file = filename
            self.file_label.config(text=os.path.basename(filename))

    def write_file(self, filename):
        """Write the input file"""
        try:
            is_3d = self.is_3d.get()
            joints = self.joints_table.get_data()
            members = self.members_table.get_data()
            loads = self.loads_table.get_data()
            supports = self.supports_table.get_data()
            pretension = self.pretension_table.get_data()

            nj = len(joints)
            nm = len(members)
            nlj = len(loads)
            nsj = len(supports)

            with open(filename, 'w') as f:
                # Header
                f.write(f"{nj}   {nm}  {nlj}  {nsj}\n\n")

                # Joints
                for row in joints:
                    if is_3d:
                        f.write(f"{row[1]}\t{row[2]}\t{row[3]}\n")
                    else:
                        f.write(f"{row[1]}\t{row[2]}\n")

                f.write("\n")

                # Members
                for row in members:
                    f.write(f"{row[1]}\t{row[2]}\t{row[3]}\n")

                f.write("\n")

                # Loads
                for row in loads:
                    f.write(f"{row[0]}\n")
                    if is_3d:
                        f.write(f"{row[1]} {row[2]} {row[3]}\n")
                    else:
                        f.write(f"{row[1]} {row[2]}\n")

                f.write("\n")

                # Supports
                for row in supports:
                    f.write(f"{row[0]}\n")
                    if is_3d:
                        f.write(f"{row[1]}\t{row[2]}\t{row[3]}\n")
                    else:
                        f.write(f"{row[1]}\t{row[2]}\n")

                f.write("\n")

                # Pretension
                for row in pretension:
                    f.write(f"{row[1]}\n")

            messagebox.showinfo("Success", f"Saved: {filename}")

        except Exception as e:
            messagebox.showerror("Error", f"Could not save file:\n{e}")


def main():
    root = tk.Tk()
    app = CableInputEditor(root)
    root.mainloop()


if __name__ == "__main__":
    main()
