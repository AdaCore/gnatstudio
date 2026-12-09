import os
import os_utils
import re
import shutil
from pathlib import Path
import GPS
from modules import Module


def example_directories():
    """Yield a '(target, examples directory)' tuple for GNAT installations on PATH."""

    # Look for a native GNAT installation first
    native = os_utils.locate_exec_on_path("gnat")
    if native:
        yield "", Path(native).absolute().parent.parent / "share" / "examples" / "gnat"

    # Then look for cross-compilers, which may be installed in a
    # different directory.
    suffix = "-gnat.exe" if os.name == "nt" else "-gnat"
    for entry in dict.fromkeys(os.get_exec_path()):
        bin_dir = Path(entry).absolute()
        examples = bin_dir.parent / "share" / "examples" / "gnat-cross"
        if examples.is_dir():
            for compiler in bin_dir.glob("*" + suffix):
                if compiler.is_file() and os.access(compiler, os.X_OK):
                    yield compiler.name[: -len(suffix)], examples


def example_title(directory):
    """Return a suitable title from the example's XML file, or the directory name."""

    xml = directory / (directory.name + ".xml")
    if xml.is_file():
        titles = re.findall(r"<title>GNAT &prefix;(.+)</title>", xml.read_text())
        if len(titles) == 1:
            return titles[0]
    return directory.name


class ExampleAction(GPS.Action):
    def __init__(self, target, example_name, gpr_file, copy_name):
        """Create an action to open a copy of the example project."""

        action_name = f"{target} {example_name}" if target else example_name
        GPS.Action.__init__(self, "open example " + action_name)
        self.gpr_file = gpr_file
        self.example_name = example_name
        self.copy_name = copy_name
        self.create(
            self.on_activate,
            filter="",
            category="Help",
            description="Load project for example " + example_name,
        )

    def on_activate(self):
        """Copy the example, load its project and open its README if present."""

        destination = str(
            GPS.MDI.directory_selector(title="Example destination directory")
        )
        if not destination:
            return

        source = self.gpr_file.parent
        copy = Path(destination) / self.copy_name
        try:
            shutil.copytree(source, copy)
        except Exception as e:
            GPS.Console().write("Can't copy the example directory: " + str(e) + "\n")
            return

        GPS.Project.load(str(copy / self.gpr_file.name))
        readme = next(copy.glob("README*"), None)
        if readme:
            GPS.EditorBuffer.get(GPS.File(str(readme)))


class GNATExamples(Module):
    def _process_examples_dir(self, target, examples):
        """Add the installation's projects to its Help submenu."""

        is_native = not target
        actions = []

        for directory in (*examples.glob("*"), *examples.glob("*/*")):
            projects = list(directory.glob("*.gpr"))

            # List native examples only if they have exactly one project.
            # For cross examples, list every project so users can pick a board.
            if is_native and len(projects) != 1:
                continue

            for project in projects:
                if len(projects) == 1:
                    name = example_title(directory)
                    copy_name = directory.name
                else:
                    # Give each board its own copy under the selected destination.
                    # For 'text_processor/text_processor_stm32f4.gpr', both
                    # the menu entry and the copy directory are named
                    # 'text_processor_stm32f4'.
                    name = copy_name = project.stem
                actions.append(ExampleAction(target, name, project, copy_name))

        submenu = (target or "Native").replace("_", "__")
        for action in sorted(actions, key=lambda a: a.example_name):
            label = action.example_name.replace("_", "__")
            action.menu(f"/Help/GNAT/Examples/{submenu}/{label}")

    def _populate_menu(self):
        """Populate the Help menu with the GNAT examples"""

        for target, examples in example_directories():
            if target not in self.menus_created:
                self._process_examples_dir(target, examples)
                self.menus_created.add(target)

    def setup(self):
        self.menus_created = set()
        self._populate_menu()

    def project_view_changed(self):
        self._populate_menu()
