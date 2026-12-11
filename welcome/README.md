# Welcome

A minimal startup screen, after
[Emacs: A welcoming experiment](https://xenodium.com/emacs-a-welcoming-experiment/).

On a graphical frame, Emacs starts on a `*welcome*` buffer: the Emacs logo centred in
the window, with "Welcome to Emacs!" beneath it, no mode line and no cursor. Any key
or mouse click dismisses it and leaves `*scratch*` in its place. The key is consumed,
not passed on to `*scratch*`. The screen re-centres itself when the window is resized.

<kbd>M-x</kbd> `welcome` shows it again.

The logo is `emacs.png` in this tap, taken from
[pearcidar/mydotfiles](https://github.com/pearcidar/mydotfiles/blob/main/.doom.d/emacs.png).
It is 200×169 pixels, so widths much beyond 300 start to look soft. Point
`my-welcome-logo` at `images/splash.svg` in `data-directory` for the stock Emacs logo.

## At startup

The screen stands down in a terminal, and when a file named on the command line or a
restored desktop has already claimed the window. Like the `dashboard` tap, it sets
`inhibit-startup-screen`, or the GNU Emacs splash would replace it.

The second-brain dashboard used to be the startup screen. It is still available as
<kbd>M-x</kbd> `dashboard`; to start on it again, set `my-dashboard-at-startup` to t and
`my-welcome-at-startup` to nil in `~/.emacs.d/before-init.el`.

## Settings

All of these are `M-x customize-group` `my-welcome`:

| Variable                | Default              | Meaning                               |
| ----------------------- | -------------------- | ------------------------------------- |
| `my-welcome-at-startup` | `t`                  | Start on the welcome screen, in a GUI |
| `my-welcome-logo`       | `emacs.png`          | Image to show, or nil for none        |
| `my-welcome-logo-width` | `300`                | Maximum logo width in pixels          |
| `my-welcome-text`       | `Welcome to Emacs!`  | Text beneath the logo, or nil         |

## Notes

The "any key" is a default binding (`[t]`) in `welcome-mode-map`. It shadows the
global map, prefixes such as <kbd>C-x</kbd> included. That is why the mode derives
from nothing rather than from `special-mode`: a parent keymap's explicit bindings would
take precedence over the default. Global minor modes with keymaps of their own still
take precedence, as minor-mode maps always do.
