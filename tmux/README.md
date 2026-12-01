# tmux

- `.config/tmux/tmux.conf`: the config, stowed into `$HOME` (`stow tmux`).
- `.config/tmux/install-tpm.sh`: installs tpm and the plugins. tmux runs it on
  its own the first time it starts without them.

## Setting up a new machine

1. Install tmux (`pacman -S tmux`). The config uses features from tmux 3.x.
2. `stow tmux`
3. Start tmux. If tpm is missing, `install-tpm.sh` clones it and installs the
   plugins in the background, then reloads the config. If you're offline, it
   tries again the next time tmux starts.

Plugins go in `~/.local/share/tmux/plugins`, not in this repo. To update them,
press `prefix U`.

## Plugins

- **catppuccin/tmux** (mocha): the theme. Window labels show the pane title,
  or the directory name when the title is empty.
- **tmux-sensible**: sensible defaults.
- **vim-tmux-navigator**: `C-h/j/k/l` move between vim splits and tmux panes
  the same way.
- **tmux-yank**: `y` in copy mode copies to the system clipboard.

## Keys

The prefix is `C-Space`. `prefix C-a` sends the prefix key to the program in
the pane.

| Key                     | Action                                                      |
|-------------------------|-------------------------------------------------------------|
| `prefix r`              | Reload the config                                           |
| `M-H` / `M-J`           | Previous window                                             |
| `M-L` / `M-K`           | Next window                                                 |
| `prefix v`              | Copy mode (vi keys)                                         |
| `v` / `C-v` (copy mode) | Start selection / toggle block selection                    |
| `y` (copy mode)         | Copy to the clipboard (tmux-yank)                           |
| `prefix V`              | Copy mode over a whole Claude Code conversation (see below) |

## Other settings

- Mouse support is on.
- Windows and panes are numbered from 1. Closing a window renumbers the rest,
  so a new window always opens at the far right.
- Programs can't rename windows. The name follows the pane's directory.
  (Claude Code would otherwise set it to its version number.)

## Claude Code (fullscreen mode)

Claude Code's fullscreen mode draws on the alternate screen. tmux's scrollback
never gets the conversation, so copy mode can only see what is on screen.

- **`prefix v`** copies what is on screen, in the normal collapsed view.
  Scroll Claude to the part you want first. The Alt scroll keys are in
  [`claude/.claude/keybindings.json`](../claude/.claude/keybindings.json):
  `M-k/j` line, `M-u/d` half page, `M-b/f` full page, `M-g` / `M-G` top /
  bottom.
- **`prefix V`** copies the whole conversation. In a Claude pane, it opens the
  transcript (`C-o`) and presses `[`, which writes the conversation into real
  scrollback. Then it enters copy mode. Claude always expands tool output in
  this dump. When you leave copy mode (`q`, `Esc`, or `y`), a
  `pane-mode-changed` hook sends `q` to close the transcript. In any other
  pane, `prefix V` is plain copy mode.

A pane counts as Claude when `pane_current_command` is `claude` or a version
number like `2.1.333`. If copy mode opens before a long conversation has
finished writing out, raise the `sleep 0.4` in the binding.

Without tmux, Claude can still copy: drag with the mouse (it copies when you let
go), use `Shift+arrows` to extend a selection, or press `C-o` then `v` to open
the transcript in `$EDITOR`.
