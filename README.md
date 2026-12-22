# emacs-config

Matt's Emacs configuration, plus the few things outside Emacs it depends on.

`emacs-config.el` is the configuration itself; `setup.sh` (Ubuntu) and `wsl.sh`
(WSL) build Emacs and install everything around it.  `msys.md`, `wsl.md` and
`kobo.md` are notes for those platforms.

## Mail

Gmail is read in mu4e, out of a maildir rather than over the network: `mbsync`
syncs `~/.mail/gmail`, `mu` indexes it, and mu4e (`<apps> p`, or `M-x mu4e`)
reads the index.  Search is instant and works with no connection; sending goes
straight to gmail's smtp server.

| file | goes to | what it does |
| --- | --- | --- |
| `mbsyncrc` | `~/.mbsyncrc` | which gmail folders to sync, and where to put them |
| `authinfo-pass` | `~/.local/bin/authinfo-pass` | prints a password from `~/.authinfo.gpg`, so mbsync and Emacs share one copy of it |
| `gpg-agent.conf` | `~/.gnupg/gpg-agent.conf` | caches the key passphrase for a working day, so background syncs do not keep asking |

mu4e runs `mbsync -a` every five minutes, mbsync asks `authinfo-pass` for the
app password, and `authinfo-pass` has to decrypt `~/.authinfo.gpg` to answer it.
On gpg's defaults -- ten minutes of cache, two hours at the outside -- that puts
a pinentry prompt on screen about once an hour, for mail arriving in the
background.  `gpg-agent.conf` sets both to eight hours, so it asks once a
working day; the trade is that the passphrase sits in gpg-agent's memory that
long.  Nothing prompts until the first decryption of a session, so the first
`mbsync` after a reboot is where it asks.

The account needs an **app password** -- gmail refuses a plain account password
over IMAP.  Make one at <https://myaccount.google.com/apppasswords> (the account
must have 2-Step Verification on), and put it in `~/.authinfo.gpg`:

```
machine imap.gmail.com login matthew.fidler@gmail.com port 993 password "abcd efgh ijkl mnop"
machine smtp.gmail.com login matthew.fidler@gmail.com port 587 password "abcd efgh ijkl mnop"
```

Quote it if it has spaces in it.  One entry is enough -- `authinfo-pass` falls
back from the imap machine to the smtp one -- but Emacs wants the smtp line to
send.  Check what the file holds without putting a password on screen:

```sh
authinfo-pass --list
```

`~/.authinfo.gpg` has to be encrypted to a key that has **not** expired.  An
expired key still decrypts, so reading keeps working and only saving breaks --
gpg will not encrypt to it, so Emacs cannot write the file back.  Check with
`gpg --list-keys`, and name the key to use on the first line of the file
itself, by key id rather than address, since one address can own several keys:

```
# -*- epa-file-encrypt-to: ("8CB11DF7273ADB54") -*-
```

To move an existing file to another key:

```sh
umask 077
gpg --quiet --decrypt ~/.authinfo.gpg | gpg --encrypt --recipient KEYID --output ~/.authinfo.gpg.new
AUTHINFO=~/.authinfo.gpg.new authinfo-pass --list    # verify before replacing
cp ~/.authinfo.gpg ~/.authinfo.gpg.bak && mv ~/.authinfo.gpg.new ~/.authinfo.gpg
```

Then install and take the first sync:

```sh
sudo apt install isync maildir-utils mu4e   # setup.sh does this too
mkdir -p ~/.mail/gmail
mbsync -a
mu init --maildir=~/.mail/gmail --my-address=matthew.fidler@gmail.com
mu index
```

`mbsync -a` runs again every five minutes from mu4e, or on demand with `U`.
`j` then `i`, `s`, `d`, `t` or `*` jumps to a folder.

Every one of those syncs decrypts `~/.authinfo.gpg`, so gpg-agent should hold
the passphrase for longer than the gap between them -- otherwise a sync stops to
ask, from inside Emacs, every ten minutes.  In `~/.gnupg/gpg-agent.conf`:

```
default-cache-ttl 28800
max-cache-ttl 28800
```

then `gpgconf --reload gpg-agent`.

Two notes on where things live.  Ubuntu hands mu4e's elisp to dh-elpa, which
byte-compiles it into `site-lisp/elpa` for each *packaged* Emacs -- and an Emacs
built into `/usr/local` is not one of those, so the only copy is the source
under `site-lisp/elpa-src/mu4e-*`.  `emacs-config.el` looks in all three places.
And mu4e must match the `mu` it talks to, so both come from the same place:
either both from apt, or both from a build of your own.

Since mu4e 1.7 the message view is Gnus', and the old `mu4e-view-show-images`
and friends do nothing.  Remote images stay blocked, which is what stops a
newsletter knowing you opened it; `gnus-blocked-images` is the knob if you want
them.

### Folders, and where archiving went

`~/.mbsyncrc` syncs Inbox, Sent, Drafts, Trash and Starred, and deliberately
skips `[Gmail]/All Mail`, which holds a copy of every message the account has
ever seen.  Local folders get plain names -- `/Inbox`, `/Sent` -- rather than
gmail's bracketed ones.

That leaves mu4e's refile mark (`r`) with nowhere local to put a message, so it
is pointed back at `/Inbox` and does nothing.  Archive with the delete mark
(`D`) instead: leaving the inbox *is* archiving on gmail, so the message drops
out of `/Inbox` and stays in All Mail, reachable from the web and from search
there.  `d` is different -- it moves to `/Trash`, which gmail empties after
thirty days.

To have All Mail locally after all, add a channel for it to `~/.mbsyncrc`,
point `mu4e-refile-folder` at it, and expect a first sync measured in hours.

## Coding agents

Six agents run here, and they run the same way: inside Emacs on the `eat`
terminal, and inside a tmux session of their own, so a conversation survives a
dropped ssh connection or an Emacs restart.

| agent | CLI | Emacs side | tmux server |
| --- | --- | --- | --- |
| Claude Code | `claude` | `claude-code.el` | `tmux -L claude` |
| Antigravity | `agy` | `emacs-config.el` | `tmux -L antigravity` |
| GitHub Copilot | `copilot` | `emacs-config.el` | `tmux -L copilot` |
| opencode | `opencode` | `emacs-config.el` | `tmux -L opencode` |
| kilo | `kilo` (also `kilocode`) | `emacs-config.el` | `tmux -L kilo` |
| OpenAI Codex | `codex` | `emacs-config.el` | `tmux -L codex` |

Six files make that work.  The five that start an agent each serve all of them:
they work out which agent they are from the name they were called by, so they
are installed once and linked under one name per agent.  The sixth, `ai-ask`, is
sourced by two of the others and has no names of its own.  Two more, `ai-auto`
and `ai-idle`, look after the agents once they are running.

| file | goes to | what it does |
| --- | --- | --- |
| `ai-tmux` | `~/.local/bin/{claude,antigravity,copilot,opencode,kilo,codex}-tmux` | starts (or re-attaches to) one tmux session per directory on that agent's private tmux server |
| `ai-tmux.conf` | `~/.config/ai-tmux.conf` | those servers' configuration: no prefix, no status line, no keys of their own |
| `ai-wt` | `~/.local/bin/{claude,antigravity,copilot,opencode,kilo,codex}-wt` | starts an agent on a fresh git worktree of the current repository |
| `ai-pr` | `~/.local/bin/{claude,antigravity,copilot,opencode,kilo,codex}-pr` | checks a pull request out into a worktree of its own and starts an agent in it |
| `ai-issue` | `~/.local/bin/{claude,antigravity,copilot,opencode,kilo,codex}-issue` | cuts a worktree for an issue, starts an agent in it and asks it to fix the issue through to a pull request |
| `ai-ask` | `~/.local/bin/ai-ask` | sourced by `ai-pr` and `ai-issue`: the session name, the not-yet-started list, what the other machines already have, and typing the request in once the agent is waiting |
| `ai-auto` | `~/.local/bin/ai-auto` | keeps both machines busy with claude agents fixing reviewed pull requests, reviewing pull requests and fixing issues in nlmixr2est, rxode2 and rxode2lincmt, as many as their memory and CPU have room for, starting new ones in Emacs as others finish, ending finished ones and pausing idle ones when memory is short |
| `claude-review` | `~/.local/bin/claude-review` | starts claude reviewing the unclaimed pull requests of rxode2 and nlmixr2est, each on the machine with the most free |
| `claude-resume` | `~/.local/bin/claude-resume` | picks back up the issues whose agent was ended before it opened a pull request, on the machine their work is on |
| `ai-summary` | `~/.local/bin/ai-summary` | opens a page in your browser of the issues whose pull requests pass every check and are reviewed, for you to go over by hand |
| `ai-mail` | `~/.local/bin/ai-mail` | mails you a subject and body through gmail, from whichever machine can read the app password; `ai-auto` mails the agents waiting on you with it |
| `ai-sessions` | `~/.local/bin/ai-sessions` | keeps the cache of every machine's agent sessions that `C-x b` lists, rewritten by tmux hooks as sessions come and go |
| `ai-idle` | `~/.local/bin/ai-idle` | lists the agents whose screens have gone still -- finished, or waiting on you -- longest idle first |

They are linked into `~/.local/bin`, not copied, so they stay in step with
`emacs-config.el`, which is loaded straight out of this checkout: a `git pull`
updates both.  `install-scripts` makes the links -- for these six and for
`worktree-cleanup`, `habit-hooks-next-slice`, `emacsreset`, `authinfo-pass` and
`bash-emacs.sh` -- and `setup.sh` and `wsl.sh` run it.  On a machine that already
has Emacs, or whose scripts were copied in by an older `setup.sh`:

```sh
~/src/emacs-config/install-scripts -n   # what would change
~/src/emacs-config/install-scripts
```

It can be run any number of times.  Copies are replaced by links, names for
agents no longer listed (`gemini-tmux` and the like) are removed, and
`bash-emacs.sh` is sourced from `~/.bashrc` if it is not already.  Run it again
after a pull that adds a script or an agent; after that it is on `PATH` itself.

opencode's installer puts its binary in `~/.opencode/bin` and adds that to `PATH`
in `~/.bashrc` -- a file only an *interactive* shell reads.  systemd starts
`emacs --daemon` with neither that directory nor `~/.local/bin`, so opencode runs
perfectly from a terminal and is invisible to `executable-find` and to every
subprocess Emacs starts.  `emacs-config.el` puts both directories back for this
Emacs and its children, just above `;;; Coding agents in a terminal.`

Each agent reads its own environment: `CLAUDE_TMUX_SESSION`, `CLAUDE_TMUX_THEME`,
`CLAUDE_TMUX_PROGRAM`, `CLAUDE_TMUX_CONF`, and the same four under
`ANTIGRAVITY_TMUX_`, `COPILOT_TMUX_`, `OPENCODE_TMUX_`, `KILO_TMUX_` and
`CODEX_TMUX_`.  Only
claude takes the theme as a switch (`--settings`); the others read the terminal's
own background colour, which eat answers for them.

Running sessions keep the configuration they started with.  To pick up a change
without losing a conversation, detach (kill the Emacs buffer), then

```sh
tmux -L claude kill-server   # ends every background session, or
tmux -L claude kill-session -t NAME
```

and start the agent again -- or, from Emacs, `M-x claude-tmux-kill`,
`M-x antigravity-tmux-kill`, `M-x copilot-cli-tmux-kill`,
`M-x opencode-tmux-kill`, `M-x kilo-tmux-kill` and `M-x codex-tmux-kill`.

### One key: `<apps> k h`

`claude-dwim` is the whole of it from the keyboard, and what it does depends on
where it is called from:

| where you are | what it does |
| --- | --- |
| in an agent terminal | `ai-tmux-list` -- every *other* conversation |
| in magit, on the trunk | cuts a worktree and starts Claude in it |
| anywhere a conversation for this directory exists | goes back to it |
| anywhere else | cuts a worktree, so the agent never churns the checkout you are reading |

The trunk is whatever `origin/HEAD` points at, or `main` or `master` where the
clone never set it.  Being *in magit on the trunk* is read as the start of a new
task, so it cuts a worktree even when the trunk already has an agent of its own;
elsewhere on the trunk it will still cut one, but only because there is nothing
here to go back to.

"A conversation for this directory" is a buffer in this Emacs when there is one,
and failing that a tmux session started here by an Emacs that has since gone --
`claude-tmux` re-attaches rather than starting a second claude, so the way back
after a restart is the same key.

`agy-dwim`, `copilot-cli-dwim`, `opencode-dwim`, `kilo-dwim` and `codex-dwim`
are the same thing for the other five agents.  `claude-dwim` is on `<apps> k h` in
`transient-apps`, `agy-dwim` on `<apps> k H`, `copilot-cli-dwim` on `<apps> k C`,
`opencode-dwim` on `<apps> k O`, `kilo-dwim` on `<apps> k K` and `codex-dwim`
on `<apps> k X`.

### The session list

`C-c a i` (`ai-tmux-list`) is to conversations what `ibuffer` is to buffers: a
`tabulated-list-mode` buffer of every session on every agent's tmux server, most
recently used first -- including ones started from another Emacs, another
machine's ssh connection, or a plain terminal -- with the directory it was
started in and whether something is already viewing it.  Agents started some
other way, which leave their sessions on the ordinary tmux server, are listed
too, as on `default`, when their names match `ai-tmux-other-session-regexp`:
`ferx-*` and `nlme-*` (the triage sessions among them) unless you change it.

The agents are shared between machines, and the list shows every machine in
`ai-tmux-hosts` (192.168.1.193 and 192.168.1.7 by default), the Host column
saying which one a session runs on, by its name in `ai-tmux-host-names`
(`sys76` and `dev1`).  The machine Emacs is on is asked directly;
each other one over ssh, which has to log in without a password
(`ssh-copy-id <host>` once, from each machine to the other).  A session on
another machine is attached to and ended over ssh, the agent staying where it
runs; one that does not answer within `ai-tmux-host-timeout` seconds is left out
with a message.

The startup dashboard shows how busy each of those machines is, one line each
under the init info: its 1, 5 and 15 minute load against its processors, and
the share of its memory in use.  A load past the processors, or memory at the
75% `ai-auto` stops starting agents at, is highlighted; a machine that does not
answer says so.  `g` in the dashboard reads them again.

`claude-issue` and `claude-pr` place a new worktree the same way `ai-auto`
does: an issue or pull request whose worktree is on the other machine goes
back there, and one with no worktree anywhere goes to whichever machine has
the most free.  On the other machine its own `ai-auto --start-here` makes the
worktree and opens Claude in its Emacs, in the background, and the session is
then shown here over ssh.  Only Claude is started this way, and only for
repositories in `~/src`; `ai-gh-place-on-freest` nil keeps every start here.

Before starting an agent on a pull request or issue that has no agent at work
on it on this machine, every one of them (`claude-pr`, `claude-issue` and the
other agents' commands, in Emacs and on the shell) asks the other machines
whether they have it already: an agent's tmux session named for it
(`<repo>-…-pr<N>--…`, `<repo>-issue<N>--…`) or its worktree in `~/src`
(ai-ask's `ai_ask_elsewhere`).  An agent at work on it there is offered to be
shown here instead, and a second one is started only when you say so; on the
shell, where it is and how to attach to it are printed, and it is started here
only if you answer yes.  The lists to pick from leave out what another machine
has a worktree of or an agent on, as they do for this one.  `ai-auto`, which
sees every machine's worktrees and agents itself, does not ask again.

| key | |
| --- | --- |
| `RET`, `o` | show this session in this Emacs, starting a client if there is none |
| `d`, `u`, `U`, `x` | mark for ending, unmark, unmark all, end the marked ones |
| `k` | end this one |
| `g` | re-read the list from tmux |
| `q` | bury it |

`C-c a j` (`ai-tmux-switch`) is the same set of sessions from the minibuffer for
when the name is already known; candidates there are named
`machine:agent/session` (`sys76:claude/...`), since two agents working in the
same directory derive the same session name, and the machine says where it runs.

`C-x b` (`ergoemacs-switch-to-buffer`, now `ai-switch-to-buffer`) offers the
same sessions after the buffers, every machine's, so one with no buffer here
yet is a switch away like any other; picking one shows it as `C-c a j` does.
So as not to wait on ssh each time, they come from a cache, `ai-sessions`: each
machine writes its sessions to `~/.cache/ai-tmux/sessions/<host>.tsv` and
copies that file to the other machines, and the agents' tmux servers rewrite it
whenever a session is created, closed or renamed (hooks in `ai-tmux.conf`).
`C-x b` also has it rewritten, in the background, for next time, which catches
what no hook saw.  A machine that was down when it changed is sent it the next
time.  Servers started before the hooks were in `ai-tmux.conf` take them with
`tmux -L claude source-file ~/.config/ai-tmux.conf`.

### Commands

Claude keeps claude-code.el's own map on `C-c c`; the other five have no package
and so no map, and borrow `C-c a` -- Antigravity the plain letters, and each
agent after it a prefix of its own (Copilot `C-c a o`, opencode `C-c a e`, kilo
`C-c a l`, Codex `C-c a x`) rather than another case of every letter, with Antigravity's letters
repeated under it:

| | Claude | Antigravity | Copilot | opencode | kilo | Codex |
| --- | --- | --- | --- | --- | --- | --- |
| the right thing for where you are | `C-c a d`, `<apps> k h` | `C-c a D`, `<apps> k H` | `C-c a O`, `<apps> k C` | `C-c a E`, `<apps> k O` | `C-c a L`, `<apps> k K` | `C-c a X`, `<apps> k X` |
| the list of every session | `C-c a i` | `C-c a i` | `C-c a i` | `C-c a i` | `C-c a i` | `C-c a i` |
| start, or return to this project's agent | `C-c a c` | `C-c a a` | `C-c a o o` | `C-c a e e` | `C-c a l l` | `C-c a x x` |
| switch between this Emacs's agent buffers | `C-c c b` | `C-c a b` | `C-c a o b` | `C-c a e b` | `C-c a l b` | `C-c a x b` |
| attach to a background tmux session | `M-x claude-tmux-switch` | `C-c a s` | `C-c a o s` | `C-c a e s` | `C-c a l s` | `C-c a x s` |
| end a background tmux session | `M-x claude-tmux-kill` | `C-c a k` | `C-c a o k` | `C-c a e k` | `C-c a l k` | `C-c a x k` |
| start on a fresh git worktree | `M-x claude-wt` | `C-c a w` | `C-c a o w` | `C-c a e w` | `C-c a l w` | `C-c a x w` |
| work on a pull request | `C-c a p` | `C-c a P` | `C-c a o p` | `C-c a e p` | `C-c a l p` | `C-c a x p` |
| fix an issue, through to a pull request | `C-c a n` | `C-c a N` | `C-c a o n` | `C-c a e n` | `C-c a l n` | `C-c a x n` |
| re-open a conversation the agent remembers | `C-c a r` | `C-c a R` | `C-c a o r` | `C-c a e r` | `C-c a l r` | `C-c a x r` |
| ...from another directory | `C-u C-u C-c c R` (asks which) | `C-u C-c a R` (lists all) | -- | `C-u C-c a e r` (this project) | `C-u C-c a l r` (lists all) | `C-u C-c a x r` (lists all) |

The prefixes are what was left rather than what one would choose: `o` went to
Copilot first, so opencode took `e`, and `k` being Antigravity's kill and `i` the
session list, kilo took `l`; and with `c`, `o`, `d` and `e` all gone, Codex took
`x`.  Each is the first letter of the agent's own name
still going spare.

`ai-tmux-agents` is the list all of this walks: each entry pairs an agent's tmux
server with the function that shows one of its sessions, so a sixth agent is one
line there and a `--attach` function of its own.

Everything that is not particular to one agent is shared in `emacs-config.el`:
`ai-term--directory` (which directory a buffer belongs to), `ai-term--theme`,
`ai-tmux--sessions` / `--read-session` / `--kill`, `ai-wt--worktree`, and --
for the five agents with no package -- `ai-term--buffer-name` /
`--buffers-for-directory` / `--all-buffers` / `--read-buffer` / `--start`, which
name a buffer after the directory an agent works in, find the ones already
running, and `eat-make` another on that agent's `<agent>-tmux`; plus
`ai-term--read-conversation` and the two filters around it, the picker of past
conversations that the agents without one of their own share, and
`ai-term--cli-conversations`, which reads a session list out of an
opencode-shaped CLI for both of the agents that have one.  Each agent's commands
are a few lines on top: `antigravity--start`, `copilot-cli--start`,
`opencode--start`, `kilo--start` and `codex--start` are one line apiece, and
Copilot and Codex -- which have resume pickers of their own -- are each the whole
agent in about a hundred lines.

Copilot's commands are spelled `copilot-cli-` rather than `copilot-`, because
`copilot.el` (the inline completion) and `copilot-chat.el` are both loaded here
and own the `copilot-` prefix between them.  The CLI it runs is still plain
`copilot`, and the tmux server, the buffer names and the environment variables
all say `copilot`.  opencode has no such neighbour, so its commands are plain
`opencode-`.

### Conversations the agent remembers

Every command above finds a conversation through tmux: a session is still
running, so there is something to re-attach to.  `C-c a r` (`claude-resume`),
`C-c a R` (`antigravity-resume`, also `agy-resume`), `C-c a o r`
(`copilot-cli-resume`), `C-c a e r` (`opencode-resume`), `C-c a l r`
(`kilo-resume`) and `C-c a x r` (`codex-resume`) are the way back in when there
is not -- after a reboot, or a `C-c a k` -- since all six agents keep their own history of what was said, quite
apart from the sessions they were said in.

Claude, Copilot and Codex have pickers of their own: `claude --resume`,
`copilot --resume` and `codex resume` list the conversations they remember and
re-open the one you choose, so those three commands are a switch and nothing
else.  `codex resume` lists this directory's by default, and `C-u C-c a x r`
asks it for `--all`.

The other three have to be given the picker, and for opposite reasons.

Antigravity will not list its conversations at all -- `agy` re-opens one named by
id (`--conversation`), or the most recent one (`--continue`), and that is the
whole of it -- so `antigravity-resume` builds the list itself, out of
`antigravity-history-file`, `~/.gemini/antigravity-cli/history.jsonl`, which is
the CLI's own record of what it has been asked: one JSON object a line, with the
conversation, the directory and the prompt.  Each conversation is offered by what
was first asked of it, annotated with when it was last spoken to, most recent
first (which is also what a bare `RET` takes), and picking one runs
`agy --conversation` on it.  By default only this directory's are listed -- this
one or a subdirectory, since agy asked from a subdirectory records that
subdirectory; with `C-u` every directory's are, annotated with where they were,
and the one you pick starts in the directory it belongs to.

opencode and kilo *will* list them -- `session list --format json` prints the id,
title, directory and times of every root session, newest first -- but their own
picker lives inside the TUI, which is no help when the reason you are looking is
that there is no TUI running.  So `opencode-resume` and `kilo-resume` read that
list, offer each conversation by the title the agent gave it, and start
`--session ID` on the one you pick.  If the CLI is missing, or too old to know
the switches, it prints nothing that parses and both fall back to `--continue` --
as they do for anything printed with a zero status that is not an array of
sessions, an `{"error": ...}` from a CLI that is not logged in being the one you
would actually hit.

kilo is opencode's fork, so the two are the same CLI here: same switches, same
JSON, and one `ai-term--cli-conversations` reading both.  They differ in one
place.  opencode scopes its list to the current project and has no switch to
widen it, so `C-u C-c a e r` means the whole *project*; kilo's `session list`
takes an `--all`, so `C-u C-c a l r` means every project on the machine, the way
`C-u C-c a R` does for Antigravity.

Two things are true of all three of these built lists.  Conversations whose
directory has since been deleted are left out: there is nowhere to start the
agent, so offering them would only fail.  On a machine that cuts a worktree per
pull request that is most of them -- 10 of 17 here -- which is worth knowing
before wondering where a conversation went.  And an id that turns out to be stale
is the CLI's problem, not ours: it says so and starts a fresh conversation.

Back to Antigravity for the one thing peculiar to it.  That its CLI writes down
the *first* prompt of a session before the conversation has an id is worked
around rather than solved: the line without an id is taken to open the
conversation named on the next line, which is right unless two sessions in the
same directory interleave.  A conversation that opened with a slash command has
nothing to be called and is listed by the head of its id instead.  One-shot
`agy -p` runs -- the hundreds a review skill leaves behind -- never reach this
file, which is what makes the list worth reading.  If the file is missing,
`antigravity-resume` falls back to `--continue`.

Either way the conversation comes back on a tmux session of its own, so it does
not disturb the one already running in that directory.  That is `ai-tmux`
noticing it was given arguments: switches like `--resume` only mean anything to
an agent that is starting, and `new-session -A` would have attached to the
running session and dropped them on the floor, so an argument makes it take a
session name nothing has instead -- `<dir>-<hash>-2`, `-3`.  Naming a session
outright with `<AGENT>_TMUX_SESSION` still goes back to that one, switches and
all, so ask for one or the other.  The same now goes for `claude-wt` and
`claude-pr` on the shell when given trailing agent args.

The one cost: a resumed conversation is no longer the session `C-c a c`,
`C-c a a`, `C-c a o o`, `C-c a e e` or `C-c a l l` finds, since those start an agent and let it derive the
directory's own session name.  `C-c a d` and its friends do find it -- the dwim
rejoin looks a session up by the directory it was started in and then attaches to
it *by name*, which is the whole difference -- and so do `C-c a i` and `C-c a j`,
the session list, which knows every session by name.

### Pull requests

`C-c a p` (`claude-pr`), `C-c a P` (`agy-pr`), `C-c a o p` (`copilot-cli-pr`),
`C-c a e p` (`opencode-pr`), `C-c a l p` (`kilo-pr`) and `C-c a x p` (`codex-pr`) put a pull request in a
worktree of its own and set the agent loose in it.  `gh` does the checkout, so a pull
request from a fork works and the branch is set up to push back to the right
place; the agent can read, build, commit and push it while the checkout you are
reading stays as you left it.

Asking with no argument completes over the repository's open pull requests,
newest first, each with its title and who opened it -- and any part of those
matches, so `dop853` or an author's name finds one as well as its number does; a
number, a `#number` or the URL of one all work, so a closed pull request can
still be typed in.  The
worktree is `~/src/<repo>-<branch>-pr<N>`, its branch made safe for a file name
(`fix/something` becomes `fix-something`) -- a flat sibling of the repository
even when asked for from inside another worktree.  Left out of the list are the
pull requests you have submitted a review of since their last commit, and the
ones an agent is at work on in their worktree.  A comment of yours is not a
review -- it may be asking the author for something -- and a worktree left
behind with no agent in it does not hide one.  Typing a number in anyway
re-enters its worktree, which re-attaches to the conversation already there.

Once the agent is waiting for input it is asked for `ai-pr-prompt`: stop if you
(the `gh` user) have already submitted a review of it since its last commit;
check no one else has said on the pull request that they are reviewing it, stopping if
someone has, and otherwise say there that it is starting a review, so it is
clear who is reviewing it; then review the pull request, fix what it finds -- except what another open pull request already
fixes, which it leaves to that one -- run `air format .` over the R it touches
before each commit -- leaving keeping it up with the trunk to another agent -- and submit a review of the
pull request (`gh pr review --comment`) saying what it changed and what it left
to which other pull request.  `C-u` first lets you edit what it is asked, and an agent
already at work in that worktree is left alone rather than asked again.

A Claude no longer running in a pull request's or an issue's worktree, but that
has had a conversation there before, is not started over: that conversation is
picked back up (`claude --continue`) and it is asked for `ai-resume-prompt`
(`AI_RESUME_PROMPT` on the shell) -- to look back for questions it asked and
problems it raised that were never settled, and settle them, asking you again
about any still waiting on you, before posting anything more to GitHub -- then
carry on where it left off.

### Issues

`C-c a n` (`claude-issue`), `C-c a N` (`agy-issue`), `C-c a o n`
(`copilot-cli-issue`), `C-c a e n` (`opencode-issue`), `C-c a l n`
(`kilo-issue`) and `C-c a x n` (`codex-issue`) are the other half: rather than pick up a branch someone has
pushed, they cut one for an issue and hand the agent the whole job.  Asking
completes over the repository's open issues the way the pull request commands
complete over pull requests, and takes a number, a `#number` or a URL.  Issues
that already have a worktree are left out, the same way, and so are issues
someone else is already at work on: one with a branch named the way these
commands name them (`issue-<N>`, `issue-<N>-part<K>`) on a remote, an open pull
request linking to it, someone else assigned, or a comment from someone else
saying they are on it.  Asking for one of those anyway says who has it and
checks you want to start on it all the same.

The worktree is `~/src/<repo>-issue<N>` on a branch `issue-<N>`, cut from a
freshly fetched `origin/main` (or whatever origin's trunk is) rather than from
HEAD.  Once the agent's terminal has drawn its prompt and gone quiet for
`ai-send-quiet-seconds`, it is asked for `ai-issue-prompt`: check no one else
is working on the issue, stopping if anyone is, and claim it -- assigning itself
and commenting that it is starting on it, so it is clear who has it -- then fix
the issue, committing and pushing often (keeping up with `origin/main` is left to another agent),
then have an independent reviewer -- codex, then agy, then kilo, then Claude Opus,
whichever still has credits (see below, and `ai-reviewer`) -- go over it until
it comes back clean, leaving any finding another open pull request already fixes
to that one, and open the pull request.  `C-u` first lets you edit what it is asked.  Asking again for an issue
whose agent is still running re-attaches to it without asking a second time --
unless the issue is not claimed yet (neither assigned to you nor said on to be
yours), as for one started before claiming was asked for: then it is asked only
for `ai-issue-claim-prompt`, to claim it.

On the shell, `claude-issue`, `agy-issue`, `copilot-issue`, `opencode-issue`,
`kilo-issue` and `codex-issue` do the same.  With no terminal to type into, a watcher left in the
background polls the agent's tmux pane instead, and types the request in with
`tmux send-keys` once it has gone still.  `AI_REVIEWER`, `AI_ISSUE_PROMPT`,
`AI_SEND_QUIET` and `AI_SEND_TIMEOUT` stand in for the Emacs variables.  The
pull request commands work the same way, with `AI_PR_PROMPT`.

Emacs and the scripts pick the reviewer the same way, through `ai-ask` (Emacs
runs it in an interactive bash, so it sees `~/.bashrc`'s variables): `codex`, then `agy`, then `kilo`, then
Claude Opus (`AI_REVIEWERS` to change the order), skipping the agent doing the work
and any reviewer that is out of credits.  Mark one out with the date its
credits come back, set at startup (`~/.bashrc`), and it lapses by itself:

```sh
export AI_AGY_OUT_UNTIL=2026-11-01     # agy is skipped until 1 November
export AI_CODEX_OUT_UNTIL=2026-11-05
export AI_KILO_OUT_UNTIL=
export AI_OPUS_OUT_UNTIL=
```

With every one out, the one back soonest is named anyway; `AI_REVIEWER` names
one reviewer outright, as
the `ai-reviewer` variable does in Emacs.  Neither `ai-pr` nor `ai-issue` asks the
agent to merge in or rebase onto the branch its work targets: keeping branches up
with it is left to another agent.  `ai-issue` cuts from, and opens its
pull request into, the trunk or `AI_ISSUE_BASE`.

`agy` works as a name for antigravity throughout, since that is what the CLI is
called.  On the shell `agy-pr`, `agy-wt` and `agy-tmux` are the same scripts as
the `antigravity-` ones; in Emacs `agy`, `agy-select-buffer`, `agy-tmux-switch`,
`agy-tmux-kill` and `agy-wt` are aliases of the `antigravity-` commands, so
`M-x agy` reaches the whole set rather than just the two that were written with
the short name.  Either name starts the same thing: an eat buffer on a detachable
tmux session, which outlives the buffer it is shown in.

`kilocode` works as a name for kilo the same way, since the CLI answers to both.
On the shell `kilocode-tmux`, `kilocode-wt` and `kilocode-pr` are the same
scripts as the `kilo-` ones and resolve to the same agent, so both names land on
the same `tmux -L kilo` session rather than two servers; in Emacs `kilocode`,
`kilocode-resume`, `kilocode-select-buffer`, `kilocode-tmux-switch`,
`kilocode-tmux-kill`, `kilocode-wt` and `kilocode-pr` are aliases.  `kilo` is the
name used everywhere else here, because it is the one the CLI spells its own
`~/.config/kilo` and `~/.local/share/kilo` with.

### Keeping agents at work: `ai-auto`

`ai-auto` runs `claude-issue` and `claude-pr` for you.  Each pass counts the
claude agents at work in each repository of `AI_AUTO_REPOS` (nlmixr2est,
rxode2 and rxode2lincmt) and starts new ones, through `emacsclient`, for as long
as a machine has room: its memory in use under 75% (`--mem`), counting 3% more
for each agent started there that pass, since a new one takes a while to grow
(`AI_AUTO_AGENT_MEM`); at least 10% of its memory and CPU free
(`AI_AUTO_MIN_FREE`); and no more than 6 started on it that pass
(`AI_AUTO_BURST`), so a pass does not set every build going at once.  Each goes
on the machine with the most free, unless its worktree is already on one.
There is no fixed number at work; `-i`, `-p` and `-f` cap the issue, review
and fix agents, should you want that (`--total` for one cap across the
repositories).  `ai-auto --loop` makes a pass every fifteen minutes;
`ai-auto --status` says what is at work and what is next, and starts nothing.

A third kind of agent (`-f 0` for none) is
the "other agent" `ai-issue-prompt` and `ai-pr-prompt` leave keeping up with
the trunk and CI to.  It is started on a pull request you have reviewed since
its last commit that still has something wrong with it: merge conflicts with
what it targets, failing checks, or a reviewer asking for changes
(`AI_AUTO_FIX_ON`, of `conflicts ci changes`).  It is asked for
`ai-fix-prompt` in the pull request's own worktree -- a review agent left there,
finished and idle, is asked to go on to it with the review still in its
conversation -- and, like a review agent, it is done once you have a review of
the pull request newer than its last commit.  None is started twice for the
same last commit and the same things wrong (`~/.cache/ai-auto.fixed`), so one
that could not be fixed waits for something to change.  The starts take turns:
a fix, then a review, then an issue, from each repository in turn, so pull
requests near the end of the line go first without holding the rest back.  `--status` also counts each
repository's open pull requests by where they stand: draft, to review, to fix
(by what is wrong), and reviewed and clean.

Each agent is started on a model fit for how hard its task is.  Before it
starts, Claude Haiku (`AI_AUTO_CLASSIFIER`) reads the issue, or the pull
request with its size and files (and, for a fix, what is wrong with it), and
judges it high, medium or low complexity (a fix once for each set of things
wrong with it): high runs on Opus
(`AI_AUTO_MODEL_HIGH`), medium on Sonnet (`AI_AUTO_MODEL_MEDIUM`), low on Haiku
(`AI_AUTO_MODEL_LOW`).  Each task is judged once (`~/.cache/ai-auto.complexity`,
which you can edit to overrule it); one that could not be judged counts as high
(`AI_AUTO_COMPLEXITY_DEFAULT`).  `AI_AUTO_CLASSIFIER=` turns this off, and every
agent gets claude's default model.  An agent already running where one is
started keeps the model it has.  `ai-auto -n` shows the model each would get,
judging (and keeping) the complexity of each it would start.

An issue's agent is done once a pull request for it -- from `issue-<N>` or any
`issue-<N>-part<K>` -- is on GitHub, and a pull request's once you have a review
of it newer than its last commit; that is where `ai-issue-prompt` and
`ai-pr-prompt` end.  An agent still for 30 minutes (`--idle`, `AI_AUTO_IDLE`)
is not counted as at work either: it has stopped, most likely on a question for you, and
another is started beside it.  `ai-idle` lists those.  An idle agent whose work
is finished -- its issue closed or its pull request up, or its pull request
closed, merged, or reviewed with nothing left to fix -- is ended each pass, to
give its memory back; its worktree and conversation are kept.

Once 75% of a machine's memory is in use (`--mem`, `AI_AUTO_MEM`), each pass
pauses its idle agents, the one idle longest first, until there is room again.  They are
listed in `~/.cache/ai-auto.paused` but not resumed by `ai-auto`, since an agent
gone still is most likely waiting on you: `claude-issue` or `claude-pr` picks the
conversation back up when you want it, and `ai-auto --status` lists them.  Only
if that leaves no room on any machine does a pass start nothing more.  `ai-auto --stop` ends every agent
it started, keeping their worktrees and conversations, and lists them in
`~/.cache/ai-auto.paused`; later passes resume those first, as memory allows,
with `claude --continue`, and drop the ones that finished meanwhile.

Agents that ended before their work was done are carried on too, ahead of new
work, on whichever machine has their worktree, continuing their conversation
(`claude --continue`): an issue worktree with a conversation, the issue still
open, no pull request up from it yet and no one else on it; or a pull request
worktree with a conversation, the pull request still to review or to fix.
Whatever ended them -- a reboot of either machine, an Emacs restart, the usage
limit -- the next pass picks them back up, so the machines can be restarted
and the work goes on where it was.  Ones paused while idle are still left for
you.  An agent still running that stopped on claude's usage limit ("You've hit
your ... limit · ... resets 1pm (America/Chicago)", read from the end of its
conversation) holds its slot, and once that time has passed it is told to
carry on (`AI_AUTO_LIMIT_PROMPT`).  While the limit is still in force, which is
the account's, a pass starts nothing and tells nothing to carry on;
`--status` says when it lifts.  One that has claude's limit menu open ("What
do you want to do? … Wait for limit to reset") is left at it: it waits on you.

The agents asking you something -- still for `--idle` minutes at a menu
(claude's questions and permission prompts) or after a reply ending in a
question mark, or at that limit menu -- are mailed to you, each with the end of
its screen and how to join it, whenever one is on the list that was not on the
last one mailed (`~/.cache/ai-auto.mailed`).  The agents merely idle are
listed under them by name only, and never set a mail off; once one has been
still for `--close-idle` minutes (`AI_AUTO_CLOSE_IDLE`, a day by default)
without asking anything, it is closed -- paused as idle, its worktree and
conversation kept, as when memory is short.

`ai-auto` runs on dev1 (`AI_AUTO_HOME`), where its cron is and where it keeps
its state -- what it paused, mailed and skipped, under `~/.cache/ai-auto.*` --
and its one-pass-at-a-time lock.  Typed on sys76, it hands itself to dev1 over
ssh, options and all, so the two machines never start the same work twice;
`AI_AUTO_HOME=` runs it where it is.

An issue agent that finds its issue needs no change -- already fixed, a
duplicate, not a bug, not worth doing -- closes it itself, with a comment giving
its reasons and evidence, as `ai-issue-prompt` now asks.  One that stops to ask
you whether to close it anyway, or says that is all that is left, is not
mailed about: `ai-auto` tells it to close the issue, with its reasons
(`AI_AUTO_CLOSE_PROMPT`), and the next pass, the issue closed, ends it.  For
claude's auto mode to let them, `~/.claude/settings.json` needs
`"Bash(gh issue close:*)"` and `"Bash(gh issue comment:*)"` in
`permissions.allow`.

A CI tier issue -- the `ci-main-failure-fast` or `ci-main-failure-full` one
GitHub Actions opens when a tier fails on the trunk, comments on with each
failing run after, and closes on the next green run (`AI_CI_LABELS`) -- is not
fixed as one issue.  `claude-issue` on one, and `ai-auto` whenever a failing
run is posted on one that no `<!-- ci-triage: RUN ... -->` comment names, start an
agent on it afresh, claimed or not, asked to sort each such run's failures
into their causes and give each cause an issue of its own (or add the run to
the open issue already on it), which agents of their own then fix like any
other.  Its comment on the CI tier issue listing them, ending in
`<!-- ci-triage: RUN ... -->` with the runs it sorted, finishes it until the
next failing run
(`ai_ask_issue_ci_prompt` in `ai-ask`; `AI_CI_ISSUE_PROMPT`).  It needs
`"Bash(gh issue create:*)"` in `permissions.allow` too.

Each pass also asks `claude auth status` on each machine.  Nothing is started
on one where claude is not logged in -- an agent there would only stop at
"Please run /login" -- and you are mailed about it once.  Once it is logged in
again, the agents whose screen ends in claude's "Not logged in" footer are told
to carry on (`AI_AUTO_LOGIN_PROMPT`), at most once an hour each.  `ai-mail` sends it through gmail, as
you, with the app password mu4e uses (`authinfo-pass`); that is only on sys76,
so dev1's cron mails through sys76, which needs gpg-agent to have the
passphrase (eight hours from when mu4e last asked for it, `gpg-agent.conf`).

Issues are taken newest first (`--oldest` for the other way) from the ones
`claude-issue` would offer, less any that are not a single task: a task list of
two or more items, a bullet list of other issues, a title or label saying
triage, tracking, epic, meta, roadmap and the like (`AI_AUTO_SKIP_WORDS`), a
label such as question or wontfix (`AI_AUTO_SKIP_LABELS`), or a body saying it
depends on or is blocked by another issue.  Pull requests are the open ones
that are not drafts, that you have not reviewed since their last commit, that
no one has claimed -- said in a comment in the last 14 days
(`AI_AUTO_CLAIM_DAYS`) that they are reviewing it, as the agents' "Starting a
review of this PR" does, with no review from them since -- and whose branch is
not checked out -- or being rebased -- in some other worktree, since gh cannot
check a branch out twice.

The worktree, the checkout and the prompt's details are all worked out on the
shell first; Emacs is asked only to open the agent's buffer, with
`save-window-excursion` (`--pop` to show it).  Left to `claude-pr` itself, the
git and gh calls held Emacs up for seconds, and a `C-g` in that time cut the
start off.  What fails to start -- a branch that has diverged here, say -- is
logged to `~/.cache/ai-auto.log` and passed over for a day
(`~/.cache/ai-auto.skip`; delete a line to try it sooner).

The agents are shared between sys76 and dev1 (`AI_HOSTS`, named by
`AI_HOST_NAMES`), and one `ai-auto`, run on either, drives both.  Each pass
asks every machine over ssh for its worktrees and the agents in them, and
counts them together.  A new agent goes where its worktree already is (a pull
request's finished review agent, for its fix) or where it was paused, and
otherwise to the machine with the most free -- of memory or processor,
whichever it is shorter of, each agent already started there that pass
counting against it (`AI_AUTO_START_COST`).  The start is run on that machine
(`ai-auto --start-here`), so the worktree is made and the agent opened in its
own Emacs; `ai-tmux-list` on either machine shows it.  Ending, pausing and
`--stop` reach the agent wherever it is.  A machine that does not answer, or
whose `ai-auto` is too old to (`git pull` there), is left out with a warning,
its paused agents kept as they are, and nothing new is started that pass:
it may have an agent on any of the candidates.

`claude-review` is `ai-auto` for reviews alone, in rxode2 and nlmixr2est
(`AI_REVIEW_REPOS`): one pass that starts claude on the pull requests no one has
claimed, each on the machine its worktree is on or else the one with the most
free, keeping up to 3 at work in each repository (`claude-review 5` for 5,
`--total` for across both).  `-n` says what it would start; any other option is
`ai-auto`'s.

`claude-resume` picks back up the issues whose agent was ended part way -- a
restart, a killed tmux server, a session ended for memory -- before it opened a
pull request, which nothing else does: `ai-auto` takes only issues with no
worktree yet.  It looks on both machines for open issues with no pull request
(none from an `issue-<N>...` branch, closing it, or naming `#N`) and no agent at
work, that have something to carry on from: a worktree with commits the trunk
lacks or changes to its files not committed, a claude conversation had in its directory, or
your `issue-<N>` branch on origin.  An empty worktree, made and never worked in,
does not count.  Each is resumed on the machine with its work, else its
conversation, else the one with the most free, through `ai-auto --start-here`:
a claude with a conversation there continues it, asked to settle what it left
open first.  `claude-resume -n` lists them and where each would go; it resumes
the newest 3 by default, `-m N` for N, `-a` for all there is room for, or name
them (`claude-resume rxode2#1714 1223`).  Nothing starts on a machine past 75% of
its memory in use (`--mem`), nor at all while a machine does not answer, and
what it starts is in `ai-auto`'s log, so `ai-auto --stop` ends it too.

A worktree made again for an issue -- by `claude-issue`, `ai-auto` or
`claude-resume` -- checks out origin's `issue-<N>` when there is one, rather
than start the branch over from the trunk, so work pushed from a worktree since
removed, or from the other machine, is carried on.

`ai-idle` lists every agent, of any kind, whose screen has not changed for 30
minutes (`-m`), longest first, with the worktree it is in; `-a` lists the busy
ones too, and `-s` prints only the session names, for scripts.  Agents started some
other way, on the ordinary tmux server, are included too, as `default`, when
their names match `AI_IDLE_OTHER` (an extended regexp, `^(ferx|nlme)-` by
default, the same as `ai-tmux-other-session-regexp` in Emacs).  The other
machines of `AI_HOSTS` are asked too, over ssh, with a HOST column (`-H` asks
only this one; `-s` and `-t`, for scripts, are only ever this one's).  `ai-idle -j`
attaches the terminal to the one idle longest; in Emacs `C-c a J`
(`ai-idle-join`) shows it there, and `C-c a I` (`M-x ai-idle`) lists them all,
longest idle first, to join one with `RET` (the keys are `ai-tmux-list`'s).
Both ask the other machines of `ai-tmux-hosts` over ssh too, so the list has a
Host column, and an agent there is joined or ended where it runs;
`C-u` first, on either, asks how many minutes count as idle.  Each run first ends the sessions with no directory left -- every pane in
a directory that has been removed, or with its program exited -- idle or not, since there is nothing left
to go back to and they only take up the machine (`--keep-dead` leaves them);
`ai-idle --prune` does only that, and `ai-tmux-list`, `ai-tmux-switch` and
`ai-idle` in Emacs run it on each machine every time they list the sessions.

### Reviewing by hand: `ai-summary`

`ai-summary` opens a page in your browser (`AI_SUMMARY_VIEWER`, `xdg-open` by
default) of what is ready for you to look over: the issues of `AI_AUTO_REPOS`
whose open pull requests all pass every check and have a review, of any age, by
a person's login -- your agents' included, a bot's not -- with no one still
asking for changes.  Below those are the issues with only part of their stack
ready, the ready pull requests that are for no issue, and last those that pass
every check but have no review yet.  Each unfolds to its
description, review, checks and files, and links to its diff; merge conflicts
are marked.  `ai-summary rxode2` looks at that repository alone, and `-n` only
writes the page, `~/.cache/ai-summary.html`, and prints where it is.

### Cleaning up worktrees

Every `-wt`, `-pr` and `-issue` leaves a worktree behind, and they pile up.
`worktree-cleanup` (linked into `~/.local/bin` by `install-scripts`) removes the
ones whose work is finished, which means one of these is true:

- the branch's HEAD is already in `main` / `origin/main`
- its content is in `main` (a squash merge)
- GitHub says its pull request was merged, or closed without merging

A worktree whose name ends in `-prN` (`ai-pr` names them
`<repo>-<branch>-prN`) is matched to pull request #N. Any other worktree is matched by its branch name.  Nothing is lost:
before a worktree goes, commits not in `main`, uncommitted changes and untracked
files are saved as patches under `~/.local/share/worktree-cleanup`.  Ignored
build output (`.o`, `.so`, `src/*.rds`) goes with the directory.  Worktrees that
are not merged, and ones with no pull request, are listed at the end and kept.

```sh
worktree-cleanup -n          # what would go, removing nothing
worktree-cleanup -f          # fetch first, then clean the nlmixr2-verse repos under ~/src
worktree-cleanup -a          # every repo under ~/src that has worktrees
worktree-cleanup rxode2      # just one
worktree-cleanup --list-patches
worktree-cleanup --clean-patches-older 30
```

`--help` lists the rest of the options.

### Copying out of an agent

Claude copies with `tmux load-buffer -w -`, and tmux only honours the `-w` --
hand this on to the terminal I am running in -- for terminals it believes
understand OSC 52.  It decides that from `terminal-features`, whose built-in
clipboard entry matches `xterm*` only; eat calls itself `eat-truecolor`, so
copies stopped at the tmux paste buffer ("copied to tmux buffer") and could not
be pasted anywhere else.  `ai-tmux.conf` therefore claims the feature for every
terminal, and forwards OSC 52 sequences programs send themselves:

```tmux
set -as terminal-features ",*:clipboard"
set -g set-clipboard on
```

The other half is in `emacs-config.el`.  tmux sends OSC 52 without naming a
selection, and eat reads a missing name as xterm's `s0` target, which only
reaches the kill ring; `eat-osc52-select-means-clipboard` reads an unnamed
selection as the clipboard instead.  It also picks the frame to copy from:
`kill-new` hands the text to the window system of whichever frame is selected
when it runs, and in a daemon that is the initial text frame, which owns no
clipboard at all -- so a copy landed in the kill ring and nowhere else.
`eat-osc52--clipboard-frame` prefers the selected frame, then the one showing the
terminal, then any graphical frame.  Each copy says how many characters it took,
so a copy that never reaches Emacs is told apart from one that arrives and goes
nowhere.

This is all inside Emacs, so it only works in an Emacs that has loaded the
current `emacs-config.el`.  A long-running `emacs --daemon` started before these
lines were written will keep saying "copied to tmux buffer" and put nothing on
the clipboard until it is restarted.

### Colours

`claude-code-theme-environment` exports `CLAUDE_TMUX_THEME=dark` or `light` from
the background mode of the frame claude is started in, and `claude-tmux` turns
that into `--settings '{"theme":"..."}'`.  A solarized-dark Emacs gets a dark
claude, a solarized-light one a light claude.  Only new sessions take it; inside
an existing session, say `/theme`.  `agy` has no such switch -- it reads the
terminal's own background colour, which eat answers for it -- so
`ANTIGRAVITY_TMUX_THEME` is exported the same way but goes unused for now.

### Terminal size

`C-<wheel-up>` and `C-<wheel-down>` zoom a terminal buffer, and the terminal is
resized to match, so the agent reflows to the new number of rows and columns.
`C-c +`, `C-c -` and `C-c 0` do the same from the keyboard.  Agent buffers also
run `my-eat-fit-columns-mode` (`C-c f`), which shrinks the text on its own while
the window is too narrow to show `my-eat-min-columns` columns -- agents wrap code
snippets and diffs to the width of their terminal, so a narrow window otherwise
mangles them.  Zooming by hand sets the size the mode grows back to.

## Emacs from the shell

A second Emacs is a second copy of every package and of the native-compilation
cache, and it cannot see the buffers -- agent terminals included -- that the
running one already has.  So `emacs` in bash is a client of the daemon:

| file | goes to | what it does |
| --- | --- | --- |
| `bash-emacs.sh` | `~/.config/bash-emacs.sh` | makes `emacs` an `emacsclient`, sourced from `~/.bashrc` |
| `emacs.service` | `~/.config/systemd/user/emacs.service` | the `systemd --user` unit `emacs --daemon` runs under |
| `emacsreset` | `~/.local/bin/emacsreset` | stops the daemon, so the next `emacs` starts a fresh one |

`emacs` opens a graphical frame where there is a display to put one on and a
terminal frame where there is not, and brings the daemon up first if it is not
running -- through `systemctl --user start emacs` on machines where systemd
manages it, so it is supervised the same way either way.  The calls a client
cannot serve are handed to the real binary untouched: `--batch`, `--script`, `-Q`
and `-q` have no init to share, and `--daemon` is what we would be connecting to.
So `emacs --batch` in a script still starts its own Emacs, as it must.

### A graphical frame over `ssh -X`

A client picks `-c` over `-t` whenever `$DISPLAY` or `$WAYLAND_DISPLAY` is set,
which is true of an `ssh -X`/MobaXterm session too -- but the daemon itself,
not the client, is what actually has to authenticate to that display, and it
only had one `XAUTHORITY` to try.  `systemd --user` imports the graphical
session's own into every unit by default, which points at the Xwayland cookie
file for the *local* display and has no entry for a forwarded one; `ssh -X`
writes its cookie to the ordinary `~/.Xauthority` instead.  A daemon that only
knows the first can't open the second: `x-open-connection` failed with
"Display ... can't be opened", and `server-create-window-system-frame` in
server.el swallows exactly that error and falls back to a *tty* frame in the
client's terminal without saying why -- which is what made this look like
`emacs` was choosing the console on its own.

`emacs.service` points `XAUTHORITY` at `~/.Xauthority` instead, so it is the
one file the daemon ever authenticates through, and `_emacs_merge_xauth` (in
`bash-emacs.sh`, run every time `emacs` needs the daemon) merges the local
Xwayland cookie into it -- needed because Wayland hands out a fresh, randomly
named cookie file every graphical login, so the merge has to happen again each
time rather than once. `ssh -X` already writes straight into `~/.Xauthority`,
so a forwarded session needs no merge at all.

`emacsreset` is how a change to `emacs-config.el` gets picked up.  The daemon
holds the config it was started with for as long as it runs, which is why a
fortnight-old daemon was still copying to the tmux buffer and nowhere else long
after that was fixed.  It saves every modified buffer first -- it restarts the
process, not the work -- and the agent conversations are in tmux rather than in
Emacs, so they survive it; `C-c a i` brings them back.

```sh
emacsreset          # the daemon
emacsreset NAME     # some other server, from `M-x server-start'
```

## R formatting with Air

[Air](https://posit-dev.github.io/air/) formats R code, and Emacs runs it
through eglot as a language server.  `setup.sh` and `wsl.sh` install it into
`~/.local/bin`; on a machine that already has Emacs:

```sh
curl -LsSf https://github.com/posit-dev/air/releases/latest/download/air-installer.sh | AIR_NO_MODIFY_PATH=1 sh
```

Every local R file starts `air language-server`, so `M-x eglot-format` formats
the buffer, or the region when there is one, in any package.  Air does nothing
but format, so eglot is kept away from what ESS already does: flymake still
runs lintr, and `M-.` and imenu still go through ESS.  R chunks inside Rmd, qmd
and Rnw files are left alone.  polymode keeps them in indirect buffers that
borrow the document's file name, and eglot would otherwise adopt them once Air
is running for the project -- after which `eglot-format` in a chunk formats the
whole document as R and wrecks the markdown around it.  Where no `air.toml` sets the indent, Air takes it from the
editor, and eglot offers `tab-width` -- 8 -- for that; `my-air-indent-as-ess`
hands it `ess-indent-offset` instead, so R still comes back indented by 2.

Saving formats the file only in a project with an `air.toml` (or `.air.toml`)
at or above it.  That file is how a package says it has moved to Air, and it is
also where the style lives -- `line-width`, `indent-width`, and `skip` for calls
such as `ini()` and `model()` whose DSL formatting would mangle.  Without one,
saving a one-line change in a package still on the old style would restyle the
whole file and bury the change in the diff.  To move a package over, add the
file and format it all at once, so the restyle lands as a commit of its own:

```sh
air format .
```

## habit-hooks, one slice at a time

[habit-hooks](https://github.com/habit-hooks/habit-hooks) runs before an agent calls its work done (see
`~/.claude/CLAUDE.md`).  Turned on in a package that has never had it, it reports
everything at once.  `habit-hooks-next-slice` (linked into `~/.local/bin` by
`install-scripts`) lets the backlog be worked through one (language, smell) slice at
a time.  It sits on top of the snooze index `.habit-hooks/snooze.json`:

```sh
habit-sensors --all --no-snooze | habit-snooze --snooze   # once: snooze everything
habit-hooks-next-slice --list             # what is left, with counts
habit-hooks-next-slice LANGUAGE SMELL     # un-snooze the files in one slice
# ... fix them ...
habit-hooks-next-slice --resnooze         # snooze whatever is still found
```

A file with nothing left to fix produces no findings, so `--resnooze` is always
safe to run.  Run it from the project's top directory.
