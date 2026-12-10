import re
import os
import os.path
import shlex
import subprocess
import mimetypes
from threading import Thread
from collections import deque
from datetime import datetime

from ranger.container.file import File
from ranger.core.loader import CommandLoader, Loadable
from ranger.core.shared import FileManagerAware
from ranger.api.commands import *
from ranger.ext.get_executables import get_executables
from ranger.ext.human_readable import human_readable
from ranger.ext.signals import SignalDispatcher

class trash(Command):
    """Move selected files to the system trash via gio."""

    def execute(self):
        selection = self.fm.thisdir.get_selection()
        if not selection:
            return
        names = ', '.join(f.relative_path for f in selection)
        self.fm.ui.console.ask(
            "Trash: %s (y/N)" % names,
            self._question_callback,
            ('n', 'N', 'y', 'Y'),
        )

    def _question_callback(self, answer):
        if answer.lower() != 'y':
            return
        selection = self.fm.thisdir.get_selection()
        self.fm.execute_command(
            ["gio", "trash"] + [f.path for f in selection],
        )
        self.fm.thisdir.load_content()


class extracthere(Command):

    def execute(self):
        """ Extract copied files to current directory """
        copied_files = tuple(self.fm.copy_buffer)

        if not copied_files:
            return

        def refresh(_):
            cwd = self.fm.get_directory(original_path)
            cwd.load_content()

        one_file = copied_files[0]
        cwd = self.fm.thisdir
        original_path = cwd.path
        au_flags = ['-X', cwd.path]
        au_flags += self.line.split()[1:]
        au_flags += ['-e']

        self.fm.copy_buffer.clear()
        self.fm.cut_buffer = False
        if len(copied_files) == 1:
            descr = "extracting: " + os.path.basename(one_file.path)
        else:
            descr = "extracting files from: " + os.path.basename(
                one_file.dirname)
        obj = CommandLoader(args=['aunpack'] + au_flags \
                + [f.path for f in copied_files], descr=descr)

        obj.signal_bind('after', refresh)
        self.fm.loader.add(obj)


class fasd_dir(Command):
    """
    Pull a list of zoxide history, present and narrow the directories with fzf, change directory on selection.
    """

    def execute(self):
        fzf = self.fm.execute_command(
            "zoxide query -l | fzf 2>/dev/tty",
            universal_newlines=True,
            stdout=subprocess.PIPE)
        stdout, stderr = fzf.communicate()
        if fzf.returncode == 0:
            fzf_file = os.path.abspath(stdout.rstrip('\n'))
            if os.path.isdir(fzf_file):
                self.fm.cd(fzf_file)
            else:
                self.fm.select_file(fzf_file)


# fzf_fasd - Zoxide + Fzf + Ranger (Interactive Style)
class fzf_fasd(Command):
    """
    :fzf_fasd

    Jump to a directory using zoxide and fzf

    URL: https://github.com/ajeetdsouza/zoxide
    URL: https://github.com/junegunn/fzf
    """

    def execute(self):
        command = "zoxide query -l | fzf -e -i --tac --no-sort"
        fzf = self.fm.execute_command(command, stdout=subprocess.PIPE)
        stdout, stderr = fzf.communicate()
        if fzf.returncode == 0:
            fzf_file = os.path.abspath(stdout.decode('utf-8').rstrip('\n'))
            if os.path.isdir(fzf_file):
                self.fm.cd(fzf_file)
            else:
                self.fm.select_file(fzf_file)


# Zoxide with ranger (Command Line Style)
# https://github.com/ranger/ranger/wiki/Commands
class cmd_fasd(Command):
    """
    :cmd_fasd

    Jump to directory using zoxide
    URL: https://github.com/ajeetdsouza/zoxide
    """

    def execute(self):
        arg = self.rest(1)
        if arg:
            directory = subprocess.check_output(
                ["zoxide", "query"] + arg.split(), universal_newlines=True).strip()
            self.fm.cd(directory)


class toggle_flat(Command):
    """
    :toggle_flat

    Flattens or unflattens the directory view.
    """

    def execute(self):
        if self.fm.thisdir.flat == 0:
            self.fm.thisdir.unload()
            self.fm.thisdir.flat = -1
            self.fm.thisdir.load_content()
        else:
            self.fm.thisdir.unload()
            self.fm.thisdir.flat = 0
            self.fm.thisdir.load_content()


class fasd(Command):
    """
    This command uses zoxide to jump to a frequently visited directory with a given substring of its path.
    """

    def execute(self):
        args = self.rest(1).split()
        if args:
            directories = self._get_directories(*args)
            if directories:
                self.fm.cd(directories[0])
            else:
                self.fm.notify("No results from zoxide", bad=True)

    def tab(self, tabnum):
        start, current = self.start(1), self.rest(1)
        for path in self._get_directories(*current.split()):
            yield start + path

    @staticmethod
    def _get_directories(*args):
        output = subprocess.check_output(["zoxide", "query", "--list"] + list(args),
                                         universal_newlines=True)
        dirs = output.strip().split("\n")
        dirs.sort(reverse=True)
        return dirs


class fzf_select(Command):
    """
    :fzf_select
    Find a file using fzf.
    With a prefix argument to select only directories.

    See: https://github.com/junegunn/fzf
    """

    def execute(self):

        if 'fzf' not in get_executables():
            self.fm.notify('Could not find fzf in the PATH.', bad=True)
            return

        fd = None
        if 'fdfind' in get_executables():
            fd = 'fdfind'
        elif 'fd' in get_executables():
            fd = 'fd'

        if fd is not None:
            hidden = ('--hidden' if self.fm.settings.show_hidden else '')
            exclude = "--no-ignore-vcs --exclude '.git' --exclude '*.py[co]' --exclude '__pycache__'"
            only_directories = ('--type directory' if self.quantifier else '')
            fzf_default_command = '{} --follow {} {} {} --color=always'.format(
                fd, hidden, exclude, only_directories)
        else:
            hidden = ('-false' if self.fm.settings.show_hidden else
                      r"-path '*/\.*' -prune")
            exclude = r"\( -name '\.git' -o -name '*.py[co]' -o -fstype 'dev' -o -fstype 'proc' \) -prune"
            only_directories = ('-type d' if self.quantifier else '')
            fzf_default_command = 'find -L . -mindepth 1 {} -o {} -o {} -print | cut -b3-'.format(
                hidden, exclude, only_directories)

        env = os.environ.copy()
        env['FZF_DEFAULT_COMMAND'] = fzf_default_command
        env['FZF_DEFAULT_OPTS'] = '--height=40% --layout=reverse --ansi --preview="{}"'.format(
            '''
            (
                batcat --color=always {} ||
                bat --color=always {} ||
                cat {} ||
                tree -ahpCL 3 -I '.git' -I '*.py[co]' -I '__pycache__' {}
            ) 2>/dev/null | head -n 100
        ''')

        fzf = self.fm.execute_command('fzf --no-multi',
                                      env=env,
                                      universal_newlines=True,
                                      stdout=subprocess.PIPE)
        stdout, _ = fzf.communicate()
        if fzf.returncode == 0:
            selected = os.path.abspath(stdout.strip())
            if os.path.isdir(selected):
                self.fm.cd(selected)
            else:
                self.fm.select_file(selected)




class fd_search(Command):
    """
    :fd_search [-d<depth>] <query>
    Executes "fd -d<depth> <query>" in the current directory and focuses the
    first match. <depth> defaults to 1, i.e. only the contents of the current
    directory.

    See https://github.com/sharkdp/fd
    """

    SEARCH_RESULTS = deque()

    def execute(self):

        self.SEARCH_RESULTS.clear()

        if 'fdfind' in get_executables():
            fd = 'fdfind'
        elif 'fd' in get_executables():
            fd = 'fd'
        else:
            self.fm.notify("Couldn't find fd in the PATH.", bad=True)
            return

        if self.arg(1):
            if self.arg(1)[:2] == '-d':
                depth = self.arg(1)
                target = self.rest(2)
            else:
                depth = '-d1'
                target = self.rest(1)
        else:
            self.fm.notify(":fd_search needs a query.", bad=True)
            return

        hidden = ('--hidden' if self.fm.settings.show_hidden else '')
        exclude = "--no-ignore-vcs --exclude '.git' --exclude '*.py[co]' --exclude '__pycache__'"
        command = '{} --follow {} {} {} --print0 {}'.format(
            fd, depth, hidden, exclude, target)
        fd = self.fm.execute_command(command,
                                     universal_newlines=True,
                                     stdout=subprocess.PIPE)
        stdout, _ = fd.communicate()

        if fd.returncode == 0:
            results = filter(None, stdout.split('\0'))
            if not self.fm.settings.show_hidden and self.fm.settings.hidden_filter:
                hidden_filter = re.compile(self.fm.settings.hidden_filter)
                results = filter(
                    lambda res: not hidden_filter.search(os.path.basename(res)
                                                         ), results)
            results = map(
                lambda res: os.path.abspath(
                    os.path.join(self.fm.thisdir.path, res)), results)
            self.SEARCH_RESULTS.extend(sorted(results, key=str.lower))
            if len(self.SEARCH_RESULTS) > 0:
                self.fm.notify('Found {} result{}.'.format(
                    len(self.SEARCH_RESULTS),
                    ('s' if len(self.SEARCH_RESULTS) > 1 else '')))
                self.fm.select_file(self.SEARCH_RESULTS[0])
            else:
                self.fm.notify('No results found.')


class fd_next(Command):
    """
    :fd_next
    Selects the next match from the last :fd_search.
    """

    def execute(self):
        if len(fd_search.SEARCH_RESULTS) > 1:
            fd_search.SEARCH_RESULTS.rotate(-1)  # rotate left
            self.fm.select_file(fd_search.SEARCH_RESULTS[0])
        elif len(fd_search.SEARCH_RESULTS) == 1:
            self.fm.select_file(fd_search.SEARCH_RESULTS[0])


class fd_prev(Command):
    """
    :fd_prev
    Selects the next match from the last :fd_search.
    """

    def execute(self):
        if len(fd_search.SEARCH_RESULTS) > 1:
            fd_search.SEARCH_RESULTS.rotate(1)  # rotate right
            self.fm.select_file(fd_search.SEARCH_RESULTS[0])
        elif len(fd_search.SEARCH_RESULTS) == 1:
            self.fm.select_file(fd_search.SEARCH_RESULTS[0])


class fzf_rga_documents_search(Command):
    """
    :fzf_rga_search_documents
    Search in PDFs, E-Books and Office documents in current directory.
    Allowed extensions: .epub, .odt, .docx, .fb2, .ipynb, .pdf.

    Usage: fzf_rga_search_documents <search string>
    """

    def execute(self):
        if self.arg(1):
            search_string = self.rest(1)
        else:
            self.fm.notify("Usage: fzf_rga_search_documents <search string>",
                           bad=True)
            return

        command = "rga %s . --rga-adapters=pandoc,poppler | fzf +m | awk -F':' '{print $1}'" % shlex.quote(search_string)
        fzf = self.fm.execute_command(command,
                                      universal_newlines=True,
                                      stdout=subprocess.PIPE)
        stdout, stderr = fzf.communicate()
        if fzf.returncode == 0:
            fzf_file = os.path.abspath(stdout.rstrip('\n'))
            self.fm.execute_file(File(fzf_file))


def show_error_in_console(msg, fm):
    fm.notify(msg, bad=True)


def navigate_path(fm, selected):
    if not selected:
        return

    selected = os.path.abspath(selected)
    if os.path.isdir(selected):
        fm.cd(selected)
    elif os.path.isfile(selected):
        fm.select_file(selected)
    else:
        show_error_in_console(f"Neither directory nor file: {selected}", fm)
        return


class tv_select(Command):
    """
    :tv_select
    Find a file using television (tv).
    """

    def execute(self):
        fm = self.fm
        fm.ui.suspend()
        try:
            proc = subprocess.Popen(['tv', 'files'], stdout=subprocess.PIPE, text=True)
            stdout, _ = proc.communicate()
            if proc.returncode not in [0, 130]:
                show_error_in_console(f"tv exited with code {proc.returncode}", fm)
                return
        finally:
            fm.ui.initialize()
        navigate_path(fm, stdout.strip())


def select_with_fzf(fzf_cmd, input, fm):
    fm.ui.suspend()
    try:
        # stderr is used to open to attach to /dev/tty
        proc = subprocess.Popen(fzf_cmd,
                                stdout=subprocess.PIPE,
                                stdin=subprocess.PIPE,
                                text=True)
        stdout, _ = proc.communicate(input=input)

        # ESC gives 130
        if proc.returncode not in [0, 130]:
            raise Exception(
                f"Bad process exit code: {proc.returncode}, stdout={stdout}")
    finally:
        fm.ui.initialize()
    return stdout.strip()


class dir_history_navigate(Command):

    def execute(self):
        lst = []
        for d in reversed(self.fm.tabs[self.fm.current_tab].history.history):
            lst.append(d.path)

        fm = self.fm
        selected = select_with_fzf(["fzf"], "\n".join(lst), fm)

        navigate_path(fm, selected)


class fzf_locate(Command):
    """
    :fzf_locate
    Find a file using fzf.
    With a prefix argument select only directories.
    See: https://github.com/junegunn/fzf
    """

    def execute(self):
        command = "locate --regex '^/home|^/data|^/data2' | fzf -e -i"
        fzf = self.fm.execute_command(command, stdout=subprocess.PIPE)
        stdout, stderr = fzf.communicate()
        if fzf.returncode == 0:
            fzf_file = os.path.abspath(stdout.decode('utf-8').rstrip('\n'))
            if os.path.isdir(fzf_file):
                self.fm.cd(fzf_file)
            else:
                self.fm.select_file(fzf_file)


def _rsync_task(fm, source_paths, dest, flags, descr):
    def refresh(_):
        fm.get_directory(dest.rstrip('/')).load_content()
    obj = CommandLoader(args=['rsync'] + flags + source_paths + [dest], descr=descr)
    obj.signal_bind('after', refresh)
    fm.loader.add(obj)


def _next_tab(fm):
    keys = sorted(fm.tabs.keys())
    if len(keys) < 2:
        return None
    idx = keys.index(fm.current_tab)
    return fm.tabs[keys[(idx + 1) % len(keys)]]


def _rsync_confirm_popup(fm, src_dir, dest_dir, n):
    label = f"{n} file{'s' if n != 1 else ''}"
    msg = f"  From: {src_dir}\n  To:   {dest_dir}"
    fm.ui.suspend()
    try:
        for tool in ('whiptail', 'dialog'):
            try:
                result = subprocess.run(
                    [tool, '--title', f'rsync {label}', '--yesno', msg, '10', '72'],
                )
                return result.returncode == 0
            except FileNotFoundError:
                continue
        fm.notify("Install whiptail or dialog for confirmation popups.", bad=True)
        return False
    finally:
        fm.ui.initialize()


class rsync_paste_newer(Command):
    """Paste copy buffer to current dir (skip if dest is newer). Tracked task."""

    def execute(self):
        copied = list(self.fm.copy_buffer)
        if not copied:
            self.fm.notify("Copy buffer is empty.", bad=True)
            return
        dest = self.fm.thisdir.path
        src_dir = os.path.dirname(copied[0].path)
        if not _rsync_confirm_popup(self.fm, src_dir, dest, len(copied)):
            return
        self.fm.copy_buffer.clear()
        self.fm.cut_buffer = False
        _rsync_task(self.fm, [f.path for f in copied], dest,
                    ['-rult'], "rsync → " + dest)


class rsync_sync_to_tab(Command):
    """Sync selected files to the next tab's directory. Tracked task."""

    def execute(self):
        tab = _next_tab(self.fm)
        if tab is None:
            self.fm.notify("No other tab open.", bad=True)
            return
        sources = self.fm.thisdir.get_selection()
        if not sources:
            self.fm.notify("No files selected.", bad=True)
            return
        dest = tab.thisdir.path
        if not _rsync_confirm_popup(self.fm, self.fm.thisdir.path, dest, len(sources)):
            return
        _rsync_task(self.fm, [f.path for f in sources], dest,
                    ['-rulth', '--info=progress2'], "rsync → " + dest)


class rsync_sync_from_tab(Command):
    """Sync selected files from the next tab into current directory. Tracked task."""

    def execute(self):
        tab = _next_tab(self.fm)
        if tab is None:
            self.fm.notify("No other tab open.", bad=True)
            return
        sources = tab.thisdir.get_selection()
        if not sources:
            self.fm.notify("No files selected in other tab.", bad=True)
            return
        dest = self.fm.thisdir.path
        if not _rsync_confirm_popup(self.fm, tab.thisdir.path, dest, len(sources)):
            return
        _rsync_task(self.fm, [f.path for f in sources], dest,
                    ['-rulth', '--info=progress2'], "rsync → " + dest)


class rsync_move_into(Command):
    """Sync selected files into the highlighted directory. Tracked task."""

    def execute(self):
        target = self.fm.thisfile
        if target is None or not target.is_directory:
            self.fm.notify("Highlight a directory first.", bad=True)
            return
        sources = self.fm.thisdir.get_selection()
        if not sources:
            self.fm.notify("No files selected.", bad=True)
            return
        dest = target.path + '/'
        if not _rsync_confirm_popup(self.fm, self.fm.thisdir.path, dest, len(sources)):
            return
        _rsync_task(self.fm, [f.path for f in sources], dest,
                    ['-rut'], "rsync → " + dest)


class copy_to_clipboard(Command):
    """:copy_to_clipboard
    Copy the currently highlighted image file's raw data into the X clipboard,
    so it can be pasted (e.g. Ctrl+V) into Word or other image-aware apps.
    """

    def execute(self):
        fm = self.fm
        f = fm.thisfile
        if not f or not f.is_file:
            fm.notify("No file selected", bad=True)
            return
        # Determine the MIME type from the file's actual content.
        # Note: ranger's File object has no get_mimetype() in this version,
        # so probe it with the `file` utility (falls back to the extension).
        mime = None
        try:
            probe = subprocess.run(
                ["file", "--brief", "--mime-type", f.path],
                capture_output=True, text=True, check=True)
            mime = probe.stdout.strip()
        except Exception:  # pylint: disable=broad-except
            mime = mimetypes.guess_type(f.path)[0]
        if not mime or not mime.startswith("image/"):
            fm.notify("Selected file is not an image: %s" % f.basename, bad=True)
            return
        executables = get_executables()
        if "xclip" in executables:
            cmd = ["xclip", "-selection", "clipboard", "-t", mime, "-i", f.path]
        elif "wl-copy" in executables:
            cmd = ["wl-copy", "-t", mime, "-i", f.path]
        else:
            fm.notify("Need xclip or wl-copy installed.", bad=True)
            return
        try:
            subprocess.run(cmd, check=True)
            fm.notify("Copied image to clipboard: %s" % f.basename)
        except Exception as exc:  # pylint: disable=broad-except
            fm.notify("Copy failed: %s" % exc, bad=True)


class RsyncProgressTask(Loadable, SignalDispatcher, FileManagerAware):
    """rsync task that parses --info=progress2 output into a live percent
    shown in ranger's taskview ("w"). Runs several sources as one task.
    """

    progressbar_supported = True

    def __init__(self, items, descr):
        # items: list of (src_path, name, dest_path_or_remote)
        SignalDispatcher.__init__(self)
        Loadable.__init__(self, self.generate(), descr)
        self.items = items
        self.percent = 0
        self.status = ""
        self.finished = False
        self.failed = None

    def get_description(self):
        if self.status:
            return "%s: %s" % (self.description, self.status)
        return self.description

    def generate(self):
        import select
        n = len(self.items)
        percent_re = re.compile(r"(\d+)%")
        for i, (src, name, dest) in enumerate(self.items):
            base = 100.0 * i / n
            self.status = name
            proc = subprocess.Popen(
                ["rsync", "-a", "--info=progress2", src, dest],
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                stdin=subprocess.DEVNULL,
            )
            fd = proc.stdout.fileno()
            tail = ""
            while proc.poll() is None:
                yield
                try:
                    ready, _, _ = select.select([fd], [], [], 0.03)
                    if ready:
                        chunk = os.read(fd, 65536)
                        if chunk:
                            tail = (tail + chunk.decode("utf-8", "replace"))[-200:]
                except (OSError, select.error):
                    pass
                match = None
                for seg in tail.replace("\r", "\n").split("\n"):
                    match = percent_re.search(seg) or match
                if match:
                    self.percent = base + float(match.group(1)) / n
                    self.status = "%s %s" % (name, match.group(0))
            rest = proc.stdout.read()
            if rest:
                tail = (tail + rest.decode("utf-8", "replace"))[-300:]
            if proc.returncode != 0:
                self.failed = "%s (exit %d): %s" % (
                    name, proc.returncode, tail.strip().replace("\r", " "))
                break
            self.percent = 100.0 * (i + 1) / n
        if self.failed is None:
            self.percent = 100.0
            self.status = ""
        self.finished = True
        self.signal_emit("after", process=None, loader=self)


class rsync_shahn(Command):
    """:rsync_shahn -
    Sync the marked (or hovered) files/folders via rsync to
    shahn:/home/shahn/rsync/<name>_<YYYYMMDD-HHMMSS>/ (one timestamped
    remote folder per item).

    With non-interactive ssh auth (key or ControlMaster) this runs as a
    background task with live progress in the taskview ("w"). Otherwise it
    falls back to the foreground terminal, where the password prompt and
    rsync's progress are visible directly.
    """

    def execute(self):
        items = self.fm.thistab.get_selection()
        if not items:
            self.fm.notify("No files selected.", bad=True)
            return
        ts = datetime.now().strftime("%Y%m%d-%H%M%S")
        jobs = []
        for item in items:
            src = item.path
            name = os.path.basename(src.rstrip("/"))
            dest = "shahn:/home/shahn/rsync/%s_%s/" % (name, ts)
            if os.path.isdir(src):
                src += "/"
            jobs.append((src, name, dest))

        probe = subprocess.run(
            ["ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=5",
             "shahn", "true"],
            capture_output=True)
        if probe.returncode == 0:
            task = RsyncProgressTask(
                jobs, "rsync -> shahn:~/rsync/*_%s" % ts)

            def report(signal):
                # The task emits the ``after`` signal with itself as ``loader``;
                # ranger's Signal exposes it as ``signal.loader`` (there is no
                # ``signal.source`` attribute).
                failed = getattr(signal.loader, "failed", None)
                if failed:
                    self.fm.notify("rsync_shahn: FAILED %s" % failed,
                                   bad=True)
                else:
                    self.fm.notify("rsync_shahn: %d item(s) -> "
                                   "shahn:/home/shahn/rsync/*_%s/"
                                   % (len(jobs), ts))

            task.signal_bind("after", report)
            self.fm.loader.add(task)
            return

        # password auth: run in the foreground so the prompt is usable
        failed = []
        with self.fm.ui.suspend():
            for src, name, dest in jobs:
                print("\nrsync: %s -> %s" % (name, dest), flush=True)
                res = subprocess.run(
                    ["rsync", "-a", "--info=progress2,name0", src, dest])
                if res.returncode != 0:
                    failed.append(name)
        if failed:
            self.fm.notify("rsync_shahn: FAILED: %s" % ", ".join(failed),
                           bad=True)
        else:
            self.fm.notify("rsync_shahn: %d item(s) -> "
                           "shahn:/home/shahn/rsync/*_%s/" % (len(jobs), ts))


class cumulative_size(Command):
    """:cumulative_size

    Calculate the cumulative size of the selection (or hovered file) with
    parallel du processes, polled through the loader so the UI stays
    responsive. Drop-in replacement for the built-in get_cumulative_size.
    """

    def execute(self):
        targets = list(self.fm.thistab.get_selection() or ())
        if not targets:
            return
        paths = [f.path for f in targets]

        nproc = os.cpu_count() or 4
        try:
            proc = subprocess.Popen(
                ["xargs", "-0", "-n", "1", "-P", str(nproc),
                 "du", "-s", "--apparent-size", "--block-size=1", "-0"],
                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL)
        except OSError as err:
            self.fm.notify("cumulative_size: %s" % err, bad=True)
            return

        # feed paths from a thread so a full stdout pipe cannot deadlock us
        def feed():
            try:
                proc.stdin.write(b"\0".join(os.fsencode(p) for p in paths)
                                 + b"\0")
                proc.stdin.close()
            except OSError:
                pass

        Thread(target=feed, daemon=True).start()

        def apply_sizes():
            out = proc.stdout.read()
            code = proc.wait()
            if code != 0:
                self.fm.notify("cumulative_size: du failed (exit %d)"
                               % proc.returncode, bad=True)
                return
            dirsize = {}
            for line in out.decode(errors="replace").split("\0"):
                size, _, p = line.partition("\t")
                if p:
                    try:
                        dirsize[os.path.abspath(p)] = int(size)
                    except ValueError:
                        pass
            for fobj in targets:
                size = dirsize.get(fobj.path)
                if size is None:
                    continue
                if fobj.is_directory:
                    fobj.cumulative_size_calculated = True
                fobj.size = size
                fobj.infostring = (("-> " if fobj.is_link else " ")
                                   + human_readable(size))
            self.fm.ui.status.request_redraw()
            self.fm.ui.redraw_main_column()

        def load():
            while proc.poll() is None:
                yield
            apply_sizes()

        self.fm.loader.add(Loadable(load(), "du: sizes"))


class subfolder_sizes(Command):
    """:subfolder_sizes

    Calculate the cumulative size of every subfolder of the selected folder
    (or the current folder if nothing selected), so the sizes are already
    shown when you enter it with l.

    Runs one "du -s" per subfolder, all in parallel via xargs -P, polled
    through the loader so the UI stays responsive.
    """

    def execute(self):
        targets = [f for f in (self.fm.thistab.get_selection() or ())
                   if f.is_directory and not f.is_link]
        if not targets:
            if self.fm.thisdir is None:
                return
            targets = [self.fm.thisdir]

        for fobj in targets:
            self._size_subfolders(fobj.path)

    def _size_subfolders(self, path):
        d = self.fm.get_directory(path)
        d.load_content(schedule=False)
        subs = [sub.path for sub in d.files_all
                if sub.is_directory and not sub.is_link]
        if not subs:
            return

        nproc = os.cpu_count() or 4
        try:
            proc = subprocess.Popen(
                ["xargs", "-0", "-n", "1", "-P", str(nproc),
                 "du", "-s", "--apparent-size", "--block-size=1", "-0"],
                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL)
        except OSError as err:
            self.fm.notify("subfolder_sizes: %s" % err, bad=True)
            return

        # feed paths from a thread so a full stdout pipe cannot deadlock us
        def feed():
            try:
                proc.stdin.write(b"\0".join(os.fsencode(p) for p in subs) + b"\0")
                proc.stdin.close()
            except OSError:
                pass

        Thread(target=feed, daemon=True).start()

        def apply_sizes():
            out = proc.stdout.read()
            code = proc.wait()
            if code != 0:
                self.fm.notify("subfolder_sizes: du failed (exit %d)"
                               % proc.returncode, bad=True)
                return
            dirsize = {}
            for line in out.decode(errors="replace").split("\0"):
                size, _, p = line.partition("\t")
                if p:
                    try:
                        dirsize[os.path.abspath(p)] = int(size)
                    except ValueError:
                        pass
            for sub in d.files_all:
                if sub.is_directory and not sub.is_link:
                    size = dirsize.get(sub.path)
                    if size is None:
                        continue
                    sub.cumulative_size_calculated = True
                    sub.size = size
                    sub.infostring = " " + human_readable(size)
            self.fm.ui.status.request_redraw()
            self.fm.ui.redraw_main_column()

        def load():
            while proc.poll() is None:
                yield
            apply_sizes()

        self.fm.loader.add(Loadable(load(), "du: %s" % path))
