"""Collects the open source and licence notices that a GitHub runner's own Windows or macOS keeps on its disk.

    python runner-notices.py OUT

A one-time job for Marc; the job `notices` of libraries.yml runs it. In the folder OUT:
    system.txt         the exact system, and the versions of some open source programs that come with it
    notices.zip        the files as they are, under system/, developer-tools/ and unsure/ and then their own path.
                       Of files with the same content only the first is in it
    notices.tsv        every one of them: group, path, size, SHA-256, and the path in the zip that holds its content
    other-names.tsv    files whose name fits but whose kind does not (pictures, programs, translations): not copied
    preinstalled.tsv   what fits in the software GitHub put on the image: only listed
    unreadable.txt     folders and files that could not be read
"""
import hashlib, os, platform, re, subprocess, sys, tempfile, zipfile

NAME = re.compile(r"licen[cs]e|notice|acknowledg|copying|copyright|third.?party|attribution|credits|eula|^legal|^oss", re.I)
KINDS = {"", ".txt", ".rtf", ".htm", ".html", ".md", ".pdf", ".terms", ".rst", ".xml", ".doc", ".docx", ".chm", ".mht",
         ".xps", ".en", ".psf", ".mit", ".bsd", ".apache", ".gpl", ".lgpl"}
WINDOWS = platform.system() == "Windows"
unreadable = []


def walk(root, skip=()):
    """The files under root whose name fits. Links are not followed."""
    skip = {os.path.normcase(s) for s in skip}
    for folder, folders, files in os.walk(root, onerror=lambda e: unreadable.append(str(e))):
        folders[:] = [f for f in folders if os.path.normcase(os.path.join(folder, f)) not in skip]
        for f in files:
            path = os.path.join(folder, f)
            if NAME.search(f) and not os.path.islink(path):
                yield path


def output_of(*command):
    try:
        done = subprocess.run(command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=300)
        return done.stdout.decode("utf-8", "replace").strip()
    except Exception as e:
        return f"({e})"


def mac_groups():
    system = [p for root in ("/System/Applications", "/System/Library", "/System/iOSSupport", "/System/DriverKit",
                             "/System/Cryptexes/App", "/System/Cryptexes/OS", "/usr", "/bin", "/sbin", "/private/etc",
                             "/Library/Documentation", "/Library/Apple", "/Library/Ruby", "/Library/WebServer", "/Library/Perl")
              for p in walk(root, ("/usr/local", "/System/Library/Templates"))]
    xcode = output_of("xcode-select", "-p").split("/Contents/")[0]
    tools = list(walk("/Library/Developer/CommandLineTools"))
    if xcode.endswith(".app"):
        tools += walk(xcode)
    others = [p for root in ("/usr/local", "/opt", "/Library/Frameworks", "/Library/Java") for p in walk(root)]
    return system, tools, [], others


def windows_groups():
    """Windows' own files belong to TrustedInstaller; an installer that GitHub ran leaves files of another owner."""
    windows = os.environ["SystemRoot"]
    sxs = os.path.join(windows, "WinSxS")
    # WinSxS last: most of what it has are second names of the files before it
    inside = list(walk(windows, (sxs, os.path.join(windows, "Temp")))) + list(walk(sxs))
    outside = [p for v in ("ProgramFiles", "ProgramFiles(x86)", "ProgramData") if os.environ.get(v) for p in walk(os.environ[v])]
    owners = owners_of(inside + outside)
    own = lambda p: owners.get(p, "").endswith("TrustedInstaller")
    store = os.path.normcase(os.path.join(os.environ["ProgramFiles"], "WindowsApps"))
    apps = lambda p: os.path.normcase(p).startswith(store)
    return ([p for p in inside + outside if own(p)], [],
            [p for p in inside if not own(p)] + [p for p in outside if apps(p) and not own(p)],
            [p for p in outside if not own(p) and not apps(p)])


def owners_of(paths):
    with tempfile.TemporaryDirectory() as work:
        names, owners = os.path.join(work, "names"), os.path.join(work, "owners")
        with open(names, "w", encoding="utf-8", errors="replace") as f:
            f.write("\n".join(paths))
        script = ("$out = foreach ($p in [IO.File]::ReadAllLines('%s')) { $o = ''; try { $o = [IO.File]::GetAccessControl($p)"
                  ".GetOwner([Security.Principal.NTAccount]).Value } catch {}; \"$o\" }; [IO.File]::WriteAllLines('%s', [string[]]$out)") % (names, owners)
        done = subprocess.run(["powershell", "-NoProfile", "-Command", script], stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        if not os.path.exists(owners):
            unreadable.append("owners: " + done.stdout.decode("utf-8", "replace"))
            return {}
        with open(owners, encoding="utf-8") as f:
            return dict(zip(paths, f.read().splitlines()))


def system_text():
    lines = [platform.platform(), f"image: {os.environ.get('ImageOS')} {os.environ.get('ImageVersion')}"]
    if WINDOWS:
        import winreg
        with winreg.OpenKey(winreg.HKEY_LOCAL_MACHINE, r"SOFTWARE\Microsoft\Windows NT\CurrentVersion") as key:
            for name in ("ProductName", "EditionID", "InstallationType", "DisplayVersion", "CurrentBuild", "UBR", "BuildLabEx"):
                try:
                    lines.append(f"{name}: {winreg.QueryValueEx(key, name)[0]}")
                except OSError:
                    pass
        system32 = os.path.join(os.environ["SystemRoot"], "System32")
        programs = [(os.path.join(system32, "OpenSSH", "ssh.exe"), "-V"), (os.path.join(system32, "curl.exe"), "--version"),
                    (os.path.join(system32, "tar.exe"), "--version")]
        try:
            lines.append("System32\\OpenSSH: " + ", ".join(sorted(os.listdir(os.path.join(system32, "OpenSSH")))))
        except OSError as e:
            lines.append(str(e))
    else:
        lines += [output_of("sw_vers"), output_of("uname", "-a"), output_of("xcode-select", "-p"), output_of("xcodebuild", "-version")]
        programs = [("/usr/bin/ssh", "-V"), ("/usr/bin/curl", "--version"), ("/usr/bin/tar", "--version"),
                    ("/usr/bin/rsync", "--version"), ("/bin/zsh", "--version"), ("/bin/bash", "--version")]
    for program in programs:
        lines += ["", " ".join(program), output_of(*program)]
    return "\n".join(lines) + "\n"


def main(out):
    os.makedirs(out, exist_ok=True)
    text = lambda name: open(os.path.join(out, name), "w", encoding="utf-8", errors="replace", newline="\n")
    with text("system.txt") as f:
        f.write(system_text())
    system, tools, unsure, others = windows_groups() if WINDOWS else mac_groups()
    kept = {}  # SHA-256: the name in the zip
    with zipfile.ZipFile(os.path.join(out, "notices.zip"), "w", zipfile.ZIP_DEFLATED, strict_timestamps=False) as z, \
         text("notices.tsv") as listed, text("other-names.tsv") as other:
        listed.write("group\tpath\tsize\tsha256\tin the zip\n")
        for group, paths in (("system", system), ("developer-tools", tools), ("unsure", unsure)):
            for path in paths:
                try:
                    if os.path.splitext(path)[1].lower() not in KINDS:
                        other.write(f"{group}\t{path}\t{os.path.getsize(path)}\n")
                        continue
                    with open(path, "rb") as f:
                        content = f.read()
                    sha = hashlib.sha256(content).hexdigest()
                    if sha not in kept:
                        name = f"{group}/{path.replace(':', '').replace(os.sep, '/').lstrip('/')}"
                        z.writestr(name, content)
                        kept[sha] = name
                    listed.write(f"{group}\t{path}\t{len(content)}\t{sha}\t{kept[sha]}\n")
                except Exception as e:
                    unreadable.append(f"{path}: {e}")
    with text("preinstalled.tsv") as f:
        for path in others:
            if os.path.splitext(path)[1].lower() in KINDS:
                f.write(f"{path}\n")
    with text("unreadable.txt") as f:
        f.write("\n".join(unreadable) + "\n")


main(sys.argv[1])
