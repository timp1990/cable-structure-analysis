"""
CABLE Analysis GUI
A graphical interface for the CABLE2 (2D) and CABLE3 (3D)
cable structure analysis programs.
"""

import tkinter as tk
from tkinter import ttk, filedialog, messagebox, scrolledtext
import subprocess
import os
import threading

class CableGUI:
    def __init__(self, root):
        self.root = root
        self.root.title("CABLE Structure Analysis")
        self.root.geometry("800x600")
        self.root.minsize(600, 400)

        # Get the directory where this script is located
        self.base_dir = os.path.dirname(os.path.abspath(__file__))

        # Program paths
        self.programs = {
            "2D Analysis (CABLE2)": os.path.join(self.base_dir, "TWOD", "CABLE2_new.exe"),
            "3D Analysis (CABLE3)": os.path.join(self.base_dir, "THREED", "CABLE3_new.exe")
        }

        self.create_widgets()

    def create_widgets(self):
        # Main frame with padding
        main_frame = ttk.Frame(self.root, padding="10")
        main_frame.grid(row=0, column=0, sticky="nsew")

        # Configure grid weights for resizing
        self.root.columnconfigure(0, weight=1)
        self.root.rowconfigure(0, weight=1)
        main_frame.columnconfigure(1, weight=1)
        main_frame.rowconfigure(5, weight=1)

        # Title
        title_label = ttk.Label(main_frame, text="CABLE Structure Analysis",
                                font=("Helvetica", 16, "bold"))
        title_label.grid(row=0, column=0, columnspan=3, pady=(0, 15))

        # Program selection
        ttk.Label(main_frame, text="Analysis Type:").grid(row=1, column=0, sticky="w", pady=5)
        self.program_var = tk.StringVar(value="2D Analysis (CABLE2)")
        program_combo = ttk.Combobox(main_frame, textvariable=self.program_var,
                                      values=list(self.programs.keys()), state="readonly", width=30)
        program_combo.grid(row=1, column=1, sticky="w", pady=5)
        program_combo.bind("<<ComboboxSelected>>", self.on_program_change)

        # Input file selection
        ttk.Label(main_frame, text="Input File:").grid(row=2, column=0, sticky="w", pady=5)
        self.input_var = tk.StringVar()
        input_entry = ttk.Entry(main_frame, textvariable=self.input_var, width=50)
        input_entry.grid(row=2, column=1, sticky="ew", pady=5, padx=(0, 5))
        ttk.Button(main_frame, text="Browse...", command=self.browse_input).grid(row=2, column=2, pady=5)

        # Output file selection
        ttk.Label(main_frame, text="Output File:").grid(row=3, column=0, sticky="w", pady=5)
        self.output_var = tk.StringVar()
        output_entry = ttk.Entry(main_frame, textvariable=self.output_var, width=50)
        output_entry.grid(row=3, column=1, sticky="ew", pady=5, padx=(0, 5))
        ttk.Button(main_frame, text="Browse...", command=self.browse_output).grid(row=3, column=2, pady=5)

        # Run button
        button_frame = ttk.Frame(main_frame)
        button_frame.grid(row=4, column=0, columnspan=3, pady=15)

        ttk.Button(button_frame, text="Edit Input Files", command=self.open_input_editor).pack(side="left", padx=5)
        ttk.Separator(button_frame, orient="vertical").pack(side="left", padx=10, fill="y")

        self.run_button = ttk.Button(button_frame, text="Run Analysis", command=self.run_analysis)
        self.run_button.pack(side="left", padx=5)

        ttk.Button(button_frame, text="View Results", command=self.view_results).pack(side="left", padx=5)
        ttk.Button(button_frame, text="Clear", command=self.clear_output).pack(side="left", padx=5)

        # Progress indicator
        self.status_var = tk.StringVar(value="Ready")
        self.status_label = ttk.Label(main_frame, textvariable=self.status_var)
        self.status_label.grid(row=4, column=2, sticky="e")

        # Output display
        ttk.Label(main_frame, text="Output:").grid(row=5, column=0, sticky="nw", pady=5)

        # Scrolled text widget for output
        self.output_text = scrolledtext.ScrolledText(main_frame, wrap=tk.WORD, width=80, height=20)
        self.output_text.grid(row=5, column=1, columnspan=2, sticky="nsew", pady=5)

        # Example files info
        info_frame = ttk.LabelFrame(main_frame, text="Example Input Files", padding="5")
        info_frame.grid(row=6, column=0, columnspan=3, sticky="ew", pady=(10, 0))

        info_text = "2D: CB21IN, CB22IN, CB23IN (in TWOD folder)\n"
        info_text += "3D: CB31IN, CB32IN, CB33IN, CB34IN (in THREED folder)"
        ttk.Label(info_frame, text=info_text).pack(anchor="w")

    def on_program_change(self, event=None):
        """Update default directory when program selection changes"""
        pass

    def open_input_editor(self):
        """Launch the input file editor"""
        editor_path = os.path.join(self.base_dir, "cable_input_editor.py")
        if os.path.exists(editor_path):
            subprocess.Popen(["python", editor_path], cwd=self.base_dir)
        else:
            messagebox.showerror("Error", "Input editor not found.")

    def get_working_dir(self):
        """Get the working directory based on selected program"""
        if "2D" in self.program_var.get():
            return os.path.join(self.base_dir, "TWOD")
        else:
            return os.path.join(self.base_dir, "THREED")

    def browse_input(self):
        """Browse for input file"""
        initial_dir = self.get_working_dir()
        filename = filedialog.askopenfilename(
            title="Select Input File",
            initialdir=initial_dir,
            filetypes=[("Input files", "*IN"), ("All files", "*.*")]
        )
        if filename:
            self.input_var.set(filename)
            # Auto-suggest output filename
            base = os.path.splitext(filename)[0]
            self.output_var.set(base + "_results.txt")

    def browse_output(self):
        """Browse for output file location"""
        initial_dir = self.get_working_dir()
        filename = filedialog.asksaveasfilename(
            title="Save Output As",
            initialdir=initial_dir,
            defaultextension=".txt",
            filetypes=[("Text files", "*.txt"), ("All files", "*.*")]
        )
        if filename:
            self.output_var.set(filename)

    def run_analysis(self):
        """Run the selected CABLE analysis program"""
        # Validate inputs
        input_file = self.input_var.get().strip()
        output_file = self.output_var.get().strip()

        if not input_file:
            messagebox.showerror("Error", "Please select an input file.")
            return

        if not output_file:
            messagebox.showerror("Error", "Please specify an output file.")
            return

        if not os.path.exists(input_file):
            messagebox.showerror("Error", f"Input file not found:\n{input_file}")
            return

        # Get program path
        program = self.programs[self.program_var.get()]
        if not os.path.exists(program):
            messagebox.showerror("Error", f"Program not found:\n{program}\n\nPlease compile the FORTRAN source first.")
            return

        # Disable run button during execution
        self.run_button.config(state="disabled")
        self.status_var.set("Running...")
        self.output_text.delete(1.0, tk.END)
        self.output_text.insert(tk.END, f"Running {self.program_var.get()}...\n\n")
        self.root.update()

        # Run in a separate thread to keep GUI responsive
        thread = threading.Thread(target=self._run_program, args=(program, input_file, output_file))
        thread.start()

    def _run_program(self, program, input_file, output_file):
        """Run the program in a background thread"""
        try:
            # Get the directory of the input file to run from there
            work_dir = os.path.dirname(input_file)
            input_basename = os.path.basename(input_file)

            # Prepare input for the program (it expects filenames via stdin)
            stdin_input = f"{input_basename}\n{output_file}\n"

            # Run the program
            result = subprocess.run(
                [program],
                input=stdin_input,
                capture_output=True,
                text=True,
                cwd=work_dir,
                timeout=300  # 5 minute timeout
            )

            # Update GUI in main thread
            self.root.after(0, self._update_results, result, output_file)

        except subprocess.TimeoutExpired:
            self.root.after(0, self._show_error, "Analysis timed out after 5 minutes.")
        except Exception as e:
            self.root.after(0, self._show_error, str(e))

    def _update_results(self, result, output_file):
        """Update the GUI with results (called from main thread)"""
        self.run_button.config(state="normal")

        # Show program output
        self.output_text.insert(tk.END, "=== Program Output ===\n")
        self.output_text.insert(tk.END, result.stdout)

        if result.stderr:
            self.output_text.insert(tk.END, "\n=== Errors ===\n")
            self.output_text.insert(tk.END, result.stderr)

        if result.returncode == 0:
            self.status_var.set("Completed successfully")
            self.output_text.insert(tk.END, f"\n\nAnalysis complete! Results saved to:\n{output_file}\n")
            self.output_text.insert(tk.END, "\nClick 'View Results' to see the output file.")
        else:
            self.status_var.set("Completed with errors")
            self.output_text.insert(tk.END, f"\n\nProgram exited with code {result.returncode}")

    def _show_error(self, message):
        """Show error message (called from main thread)"""
        self.run_button.config(state="normal")
        self.status_var.set("Error")
        messagebox.showerror("Error", message)

    def view_results(self):
        """View the output file"""
        output_file = self.output_var.get().strip()

        if not output_file:
            messagebox.showinfo("Info", "No output file specified.")
            return

        if not os.path.exists(output_file):
            messagebox.showinfo("Info", f"Output file not found:\n{output_file}\n\nRun the analysis first.")
            return

        # Read and display the file
        try:
            with open(output_file, 'r') as f:
                content = f.read()

            self.output_text.delete(1.0, tk.END)
            self.output_text.insert(tk.END, f"=== Results from {os.path.basename(output_file)} ===\n\n")
            self.output_text.insert(tk.END, content)
            self.output_text.see(1.0)  # Scroll to top

        except Exception as e:
            messagebox.showerror("Error", f"Could not read file:\n{e}")

    def clear_output(self):
        """Clear the output display"""
        self.output_text.delete(1.0, tk.END)
        self.status_var.set("Ready")


def main():
    root = tk.Tk()
    app = CableGUI(root)
    root.mainloop()


if __name__ == "__main__":
    main()
