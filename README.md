# code-scanner

code-scanner looks for signs of malicious code in a software project that you
received from someone else, without running any of it:

    code-scanner DIRECTORY

It also describes what a Django project is for and how it is built:

    code-scanner --describe DIRECTORY

The goal is a tool that tells what any software project does, whatever languages
it is written in, and proves it where possible. So far, the scan is a first check for
malice. It applies general rules to files of all kinds, and it understands two
languages in depth: Python and the shell (sh, bash and the like).

**A clean report does not prove that a project is safe.** Whoever knows the rules
can write code that passes them; `examples/missed` has some that does. Reject bad
projects early and decide what to read with the help of the report, then run the
project in a sandbox (see below) all the same.

## Installation

code-scanner is written in Haskell and uses only libraries that come with the
compiler. On Debian 13:

    sudo apt install ghc cabal-install
    cabal --config-file=/dev/null build
    cp "$(cabal --config-file=/dev/null list-bin code-scanner)" ~/.local/bin/

The option keeps cabal from asking Hackage for its package list, which is not
needed.

## Reading the report

Findings are sorted by severity, the worst at the end:

- `HIGH`: rarely has a harmless explanation. Read the code before anything else.
- `MEDIUM`: common in malware, but also in honest code; or something that cannot be
  analyzed, such as machine code and archives.
- `LOW`: what the project can do (start programs, use the network). A map for
  your own review: does a project like this need it?

The exit status is 0 if there is nothing above `LOW`, 1 if there is, and 2 if the
scan failed.

## What it looks for

- `TextRules.hs`, in any text: downloads piped to a shell, remote shells, drop
  sites, public IP addresses, places that hold secrets or start programs, and
  hidden characters.
- `ProjectRules.hs`, in any project: files that run by themselves (git hooks and
  configuration, editor tasks, `.envrc`, AI agent hooks, installation scripts),
  dependencies from unusual places, and files that are not what their name says.
- `Language/Python`, in source code and notebooks: decoded or downloaded data that
  gets executed, disguised lookups, work done on mere import or installation.
- `Language/Shell`, in scripts: decoded or downloaded data that gets executed, by
  whatever detour through variables, functions and files; secrets sent over the
  network, disguised program names, destruction, protections switched off, traces
  removed.

Code within code counts, too: a shell command in a Python program, for instance, or
a Python program in a shell script. Shell commands in makefiles, Dockerfiles and the
configuration of CI services only get the general rules so far.

It does not report access to files yet. It does not look for ordinary bugs, and it
does not fetch the project's dependencies, though they run with the same rights.
Once they are installed inside the project, scan it again to cover them.

## Describing a Django project

`--describe` prints one fact per line, and each line starts with what it is about, so
that `grep '^route'` picks a part. `examples/bookshop.txt` is the description of
`examples/honest/bookshop`.

- `name`, `purpose`: what the README says.
- `size`, `django`, `database`, `needs`: the basics, and the packages it declares.
- `central`: the models that most of the rest depends on.
- `feature`, `server`: what it can do, judging by the libraries it imports, and the
  hosts that addresses in its code lead to.
- `app`, `model`, `relation`: the structure, and which app imports which.
- `route`: for each URL the HTTP methods, the view and, in brackets, what restricts
  access. `*` stands for any other method.
- `command`, `task`, `signal`, `middleware`: what runs without a URL of its own.
- `remark`: what to know before you take it over, such as an unsupported version of
  Django, a secret key in the source code, or views that accept changes without a
  login check.
- `uncertain`: code that may make the description wrong, such as changes to Django at
  run time, and imports for which there is no source.
- `skipped`: files that were left out.
- `scan`: the findings of the scan, by rule.

The author of the project may want it to look harmless, so nothing is taken at its
word:

- Text in quotes comes from the project. It is a claim, not a finding.
- A name keeps every meaning that any statement may give it. If there are several, or
  one that cannot be followed, nothing is concluded from it.
- `[login_required]` and the like mean that a check of Django or of Django REST
  framework itself is certain to run before any code of the project. Whatever else looks
  like a check is `[unproven: ...]`, because anybody can call a function
  `login_required`. That is a reason to read it, not a verdict: many honest projects
  have checks of their own.
- Who counts as logged in is another question. Look at the remarks about code that
  signs users in, and at the middleware.

Nothing of this is a proof. Python code can change anything while it runs, and not every
way to do so is recognized: read the lines `uncertain` and `scan` first. What is computed
at run time is shown in parentheses, if at all. Fields and routes of libraries are not
included: `(the Django admin)` is one line.

## Before you scan

Do not open the project in an editor, do not enter it with a shell that has
direnv or a git prompt, and run no git command inside it: each of these can run
its code.

## Running the project

Work on a copy, as an unprivileged user, in a sandbox that sees neither your home
directory nor the network. With `apt install bubblewrap`:

    box() {
        bwrap --unshare-all --die-with-parent --new-session --clearenv \
            --setenv PATH /usr/bin --setenv HOME /tmp \
            --ro-bind /usr /usr --symlink usr/bin /bin \
            --symlink usr/lib /lib --symlink usr/lib64 /lib64 \
            --proc /proc --dev /dev --tmpfs /tmp \
            --bind "$PWD" /work --chdir /work "$@"
    }

    cd copy-of-project
    box ./program

Installing dependencies can run code too, so do that in the box as well. It needs
the network: `box --share-net --ro-bind /etc/resolv.conf /etc/resolv.conf ...`.
Afterwards treat the copy as hostile: the project could have changed any file in it.

A sandbox shares your kernel. For a project that you have real doubts about, use
a virtual machine without network access.

## How it works

`Scan.hs` reads the files and applies the rules, which are pure functions, to
several files at once. Each supported language has a directory in `src/Language`
with a parser of our own and rules for the syntax tree. For Python, `Names.hs` finds
out which system functions an expression may refer to, whatever they are called
there, and `Origins.hs` which expressions carry decoded or downloaded data. For the
shell, `Values.hs` finds out what words may expand to, and `Flow.hs` where decoded,
downloaded and secret data goes. All of them ignore in which order statements run:
they err towards reporting too much. `Languages.hs` passes code within code on to the
rules of its language.

`Describe.hs` connects the files instead of looking at each alone.
`Language/Python/Project.hs` finds out everything that a name may refer to. On top of it,
`src/Django` finds the settings and apps (`Site.hs`), the models, routes and views,
decides which access checks are certain (`Access.hs`), and puts the description together
(`Description.hs`). `Shown.hs` makes sure that no text of the project gets into the output
unescaped.

Hostile files can be expensive, but not without limit: code-scanner gives up when it needs
more than 4 GB of memory, and on a description after five minutes.

## Tests

    cabal --config-file=/dev/null test

They include the programs in `examples`, harmless samples of honest and of hostile
code with the findings expected for each.

Code that we read differently from the language itself would be a place to hide
things. `test/Oracle.hs` therefore compares our syntax trees with those of the
installed Python and bash, for all source files below some directories, without
running them:

    cabal --config-file=/dev/null run oracle -- /usr/lib/python3* /usr/bin

In GitLab, `.gitlab-ci.yml` runs both on every push to master.
