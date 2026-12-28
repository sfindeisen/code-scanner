# pyvet

pyvet looks for signs of malicious code in a Python project that you received
from someone else, without running any of it:

    ./pyvet.py DIR

It needs Python 3.11 or later (Debian 12 and later) and nothing else.

**A clean report does not prove that a project is safe.** Whoever knows the rules
can write code that passes them; `examples/missed` has some that does. Use pyvet
to reject bad projects early and to decide what to read; then run the project in
a sandbox (see below) all the same.

## Reading the report

Findings are sorted by severity, the worst at the end:

- `HIGH`: rarely has a harmless explanation. Read the code before anything else.
- `MEDIUM`: common in malware, but also in honest code; or something that pyvet
  cannot analyze, such as machine code, archives and pickles.
- `LOW`: what the project can do (start programs, use the network). A map for
  your own review: does a project like this need it?

The exit status is 0 if there is nothing above `LOW`, 1 if there is, and 2 if the
scan failed.

## What it looks for

- `project.py`: files that run by themselves (`.pth`, `setup.py`, git hooks and
  configuration, VS Code tasks, `.envrc`, AI agent hooks), dependencies from
  outside PyPI, bytecode, and files that are not what their name says.
- `source.py`: Python code, including notebooks. Decoded or downloaded data that
  gets executed, disguised lookups, work done on mere import or installation.
- `text.py`: any text. Downloads piped to a shell, remote shells, drop sites,
  public IP addresses, places that hold secrets or start programs, and hidden
  characters.

It does not report access to files yet. It does not look for ordinary bugs, and
it does not check the project's dependencies, though they run with the same
rights. Once they are installed in a `.venv` inside the project (see below), scan
it again to cover them.

## Before you scan

Do not open the project in an editor, do not enter it with a shell that has
direnv or a git prompt, and run no git command inside it: each of these can run
its code.

## Running the project

Work on a copy, as an unprivileged user, in a sandbox that sees nothing of your
home directory. With `apt install bubblewrap python3-venv`:

    box() {
        bwrap --unshare-all --die-with-parent --new-session --clearenv \
            --setenv PATH /usr/bin --setenv HOME /tmp \
            --ro-bind /usr /usr --symlink usr/bin /bin \
            --symlink usr/lib /lib --symlink usr/lib64 /lib64 \
            --proc /proc --dev /dev --tmpfs /tmp \
            --bind "$PWD" /work --chdir /work "$@"
    }

    cd copy-of-project
    box python3 -m venv .venv
    box --share-net --ro-bind /etc/resolv.conf /etc/resolv.conf \
        .venv/bin/pip install --only-binary :all: -r requirements.txt
    box .venv/bin/python main.py

Only the second step has network access. `--only-binary :all:` makes pip refuse
source packages, whose `setup.py` would run at that point. Afterwards treat the
copy as hostile: the project could have changed any file in it.

A sandbox shares your kernel. For a project that you have real doubts about, use
a virtual machine without network access.

## Tests

    python3 -m pytest

They include the programs in `examples`, harmless samples of honest and of
hostile code with the findings expected for each. In GitLab, `.gitlab-ci.yml` runs
them on every push to master.
