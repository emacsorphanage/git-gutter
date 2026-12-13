# git-gutter.el

<!-- This fork is not on MELPA; the MELPA badges refer to emacsorphanage/git-gutter.
[![melpa badge][melpa-badge]][melpa-link]
[![melpa stable badge][melpa-stable-badge]][melpa-stable-link]
-->
![Made for GNU Emacs](https://img.shields.io/badge/Made%20for-GNU%20Emacs-7F5AB6?logo=gnuemacs&logoColor=white)
[![gh actions badge][gh-actions-badge]][gh-actions-link]

## Status of this fork

This repository is a fork of
[emacsorphanage/git-gutter](https://github.com/emacsorphanage/git-gutter).
The upstream repository is in the Emacs orphanage, and nobody merges its
pull requests. In this fork I review the pull requests that are open
upstream, merge the ones that work, and fix the CI. The goal is to become
the maintainer of the upstream repository and to push this work there.

Each pull request is merged with its author's commits unchanged, so that
it shows as merged upstream once this work reaches the upstream
repository. Fixes to a pull request are separate commits after the
author's.

The changes, including the pull requests merged so far, are listed in
[CHANGELOG.md](CHANGELOG.md). The first release from this fork is
0.94.0.

### Versioning

From 0.94.0 on, this project follows
[Semantic Versioning](https://semver.org/spec/v2.0.0.html) and records
its changes in [CHANGELOG.md](CHANGELOG.md), in the format of
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

The public API consists of the commands, the user options (`defcustom`)
and faces, the variables `git-gutter:view-diff-function`,
`git-gutter:clear-function` and `git-gutter:init-function`, and the
`git-gutter-hunk` structure; git-gutter-fringe uses the last two groups.

### Installing this fork

MELPA builds the upstream repository, so `M-x package-install` installs
upstream's version. To use this fork with Emacs 29 or higher:

```lisp
(package-vc-install
 '(git-gutter :url "https://github.com/alberti42/fork-git-gutter"))
```

With straight.el:

```lisp
(straight-use-package
 '(git-gutter :host github :repo "alberti42/fork-git-gutter"))
```

## Introduction

`git-gutter.el` is an Emacs port of the Sublime Text plugin
[GitGutter](https://github.com/jisaacks/GitGutter).


## Features

- Asynchronous updating
- [Live updating](#live-updating)
- [Support multiple VCS](#backends)
- Support Tramp
- Work without `vc-mode`


## Screenshot

![Screenshot of git-gutter.el](image/git-gutter2.png)


## Requirements

* Emacs 27.1 or higher
* [Git](http://git-scm.com/)(1.7.0 or higher)


## Installation

To install this fork, see [Installing this fork](#installing-this-fork).
The instructions below install the upstream version.

You can install `git-gutter.el` from [MELPA](http://melpa.org) with package.el
(`M-x package-install git-gutter`), with [el-get](https://github.com/dimitri/el-get),
or with another package manager of your choice


## Global Minor Mode and Minor Mode

`git-gutter.el` provides a global minor-mode(`global-git-gutter-mode`)
and minor-mode(`git-gutter-mode`).

If you want to use `git-gutter` for files in git repository.  You add
following s-exp in your configuration file(`~/.emacs.d/init.el` or
`~/.emacs`).

```lisp
(global-git-gutter-mode +1)
```

Other case, you want to use `git-gutter` for some files, you can use `git-gutter-mode`.
Following example of enabling `git-gutter` for some mode.

```lisp
(add-hook 'ruby-mode-hook 'git-gutter-mode)
(add-hook 'python-mode-hook 'git-gutter-mode)
```

## Commands

`git-gutter.el` provides following commands.
**Obsoleted interfaces will be removed when 1.0 released.**

#### `git-gutter:next-hunk`

Jump to next hunk

#### `git-gutter:previous-hunk`

Jump to previous hunk

#### `git-gutter:end-of-hunk`

Move to end of current hunk

#### `git-gutter:mark-hunk`

Mark current hunk.

#### `git-gutter:set-start-revision`

Set the start revision from which git-gutter performs the diffs.

You can also set the variable `git-gutter:start-revision` as a
directory-local variable.

#### `git-gutter:popup-hunk`

Popup current diff hunk(alias `git-gutter:popup-diff`)

While a window shows the popup buffer, it follows point: when point
moves onto another hunk, the popup buffer shows that hunk. When point is
on no hunk, the popup buffer shows only the line "# Move point to a hunk
to show its diff". With an active region, the popup buffer shows all
hunks that overlap the region, one after another. Closing the popup
window stops the following. When point is on no hunk,
`git-gutter:popup-hunk` opens the popup window anyway.

#### `git-gutter:reveal-hunk`

Show the hunk at point below its last line, in the buffer itself, with
the faces of the popup; with an active region, show each hunk that
overlaps the region below itself. It disappears when point leaves the
hunks or the buffer is edited. `git-gutter-reveal-mode` does the same
without a key press. `git-gutter:pin-hunk` keeps it. The old name
`git-gutter:popup-hunk-inline-at-point` is obsolete.

#### `git-gutter-reveal-mode`

Minor mode that shows the hunk at point as `git-gutter:reveal-hunk`
does, without a key press: the hunk appears below its last line as soon
as point moves onto it, or after `git-gutter:reveal-delay` seconds
of idle time (default 0), and disappears when point leaves it or the
buffer is edited. With an active region, it shows each hunk that
overlaps the region below itself.
`global-git-gutter-reveal-mode` turns it on in every file buffer.

#### `git-gutter:pin-hunk`

Pin the hunk at point. A pinned hunk shows its diff below it, as
`git-gutter-reveal-mode` does, also when point leaves it or the
window scrolls: you can read a long hunk, or keep the hunks you are
reviewing in view. With an active region, each hunk of the region is
pinned. A pin follows its hunk through edits and updates, and disappears
with it.

`git-gutter:unpin-hunk` unpins the hunk at point, or each hunk of the
region.

A click on a diff shown in the buffer, revealed or pinned, moves point
to the first line of the clicked hunk, so the hunk commands work on it.

`git-gutter:reveal-and-pin-all-hunks` shows the diff below every hunk
of the buffer: it pins each hunk that is not pinned yet on its own, and
keeps the pins that exist. `git-gutter:unpin-all-hunks` unpins them
all.

#### `git-gutter:stage-hunk`

Stage current hunk. You can use this command like `git add -p`.
This command is supported only for `git`.

#### `git-gutter:revert-hunk`

Revert current hunk

#### `git-gutter`

Show changes from last commit or Update change information.
Please execute this command if diff information is not be updated.

#### `git-gutter:update-all-windows`

Update git-gutter information of buffers in all visible window.


## Sample Configuration

```lisp
(require 'git-gutter)

;; If you enable global minor mode
(global-git-gutter-mode t)

;; If you enable git-gutter-mode for some modes
(add-hook 'ruby-mode-hook 'git-gutter-mode)

;; Update the signs
(global-set-key (kbd "C-c v g") #'git-gutter)

;; Jump to next/previous hunk
(global-set-key (kbd "C-c v n") #'git-gutter:next-hunk)
(global-set-key (kbd "C-c v p") #'git-gutter:previous-hunk)

;; Show the hunk at point: in a popup window, or below the hunk
(global-set-key (kbd "C-c v P") #'git-gutter:popup-hunk)
(global-set-key (kbd "C-c v r") #'git-gutter:reveal-hunk)
;; Or show it whenever point is on a hunk (a minor mode)
(global-set-key (kbd "C-c v R") #'git-gutter-reveal-mode)

;; Keep the hunk shown below it, or stop
(global-set-key (kbd "C-c v i") #'git-gutter:pin-hunk)
(global-set-key (kbd "C-c v I") #'git-gutter:unpin-hunk)

;; Stage, revert (kill) and mark the current hunk
(global-set-key (kbd "C-c v s") #'git-gutter:stage-hunk)
(global-set-key (kbd "C-c v K") #'git-gutter:revert-hunk)
(global-set-key (kbd "C-c v SPC") #'git-gutter:mark-hunk)
```

The keys use the prefix `C-c v`: Emacs reserves `C-c` followed by a letter
for users. Keys under `C-x`, such as `C-x v =` (`vc-diff`) or `C-x n`
(narrowing), would replace commands of Emacs itself.

## Directory-local variables

### Set starting revision for diffs

Using directory-local variables, you can set the start revision for diffs
for any file in the current directory:

``` lisp
;;; .dir-locals.el
((prog-mode . ((git-gutter:start-revision . "my-branch"))))
```

### Show the commits of a hunk

While a start revision is set, a hunk lists the commits that made it:
the commits after the start revision that wrote the lines it adds or
removed the lines it deletes, newest first, one line each, and "Not
committed yet" for changes not committed. With a start revision before
the commits to review, this shows who changed what. The popup of
`git-gutter:popup-hunk` shows the lines before the hunk, the inline view
(`git-gutter:reveal-hunk`, `git-gutter-reveal-mode`)
above it. git finds the commits in the background; until it answers, the
line is "…". `git-gutter:hunk-header` composes each line from a format,
nil shows nothing:

``` lisp
;; Default: short hash, subject, author and date
(custom-set-variables
 '(git-gutter:hunk-header "%h %s (%a, %d)")
 '(git-gutter:hunk-header-date-format "%Y-%m-%d"))
```

The format has `%r` (the start revision, as set), `%H` (commit hash),
`%h` (short hash), `%s` (first line of the commit message), `%a`
(author), `%e` (author's e-mail address), `%d` (author date) and `%%`.
`git-gutter:hunk-header` can also be a function, called for each commit
with a plist with the keys `:revision`, `:hash`, `:short-hash`,
`:subject`, `:author`, `:email` and `:date` (a Lisp time value), which
returns the line:

``` lisp
(setq git-gutter:hunk-header
      (lambda (info)
        (format "%s by %s" (plist-get info :subject) (plist-get info :author))))
```

The lines have the face `git-gutter:hunk-header`. Only git is supported.

## Customize

### Live updating

If you set `git-gutter:update-interval` to a number larger than 0,
`git-gutter` compares the unsaved buffer with the original version each
time Emacs has been idle for that many seconds, for example after you
stop typing. With 0.1, the signs follow your edits. The default, `nil`,
means no live updates:

```lisp
(custom-set-variables
 '(git-gutter:update-interval 0.1))
```

A live update writes the buffer to a temporary file and runs `diff` on
it asynchronously. The original version is read from the version
control system once, and again after each full update, for example when
you save the buffer.

You can stop timer by `git-gutter:cancel-update-timer` and starts by `git-gutter:start-update-timer`.

### Look and feel

![Screenshot of multiple characters in gutter](image/git-gutter-multichar.png)

You can change the signs and those faces.

```lisp
(custom-set-variables
 '(git-gutter:modified-sign "  ") ;; two space
 '(git-gutter:added-sign "++")    ;; multiple character is OK
 '(git-gutter:deleted-sign "--"))

(set-face-background 'git-gutter:modified "purple") ;; background color
(set-face-foreground 'git-gutter:added "green")
(set-face-foreground 'git-gutter:deleted "red")
```

You can change minor-mode name in mode-line to set `git-gutter:lighter`.
Default is " GitGutter"

```lisp
;; first character should be a space
(custom-set-variables
 '(git-gutter:lighter " GG"))
```


### Using full width characters

![Screenshot of using full-width character as diff sign](image/git-gutter-fullwidth.png)

Emacs has `char-width` function which returns character width.
`git-gutter.el` uses it for calculating character length of the signs.
But `char-width` does not work for some full-width characters.
So you should explicitly specify window width, if you use full-width
character.

```lisp
(custom-set-variables
 '(git-gutter:window-width 2)
 '(git-gutter:modified-sign "☁")
 '(git-gutter:added-sign "☀")
 '(git-gutter:deleted-sign "☂"))
```

### Backends

`git-gutter.el` supports following version control systems

- [Git](http://git-scm.com/)(1.7.0 or higher)
- [Mercurial](https://www.mercurial-scm.org/)
- [Subversion](https://subversion.apache.org/)(1.8 or higher)
- [Bazaar](http://bazaar.canonical.com/en/)
- [Jujutsu](https://github.com/jj-vcs/jj)


You can set backends which `git-gutter.el` will be used.
Default value of `git-gutter:handled-backends` is `'(git)`. If you want to use
`git-gutter.el` for other VCS, please change value of `git-gutter:handled-backends` as below.

```lisp
;; Use for 'Git'(`git`), 'Mercurial'(`hg`), 'Bazaar'(`bzr`), 'Subversion'(`svn`) and 'Jujutsu'(`jj`) projects
(custom-set-variables
 '(git-gutter:handled-backends '(git hg bzr svn jj)))
```

`git-gutter.el` uses the first backend in `git-gutter:handled-backends`
that recognizes the file's directory. A jj repository created with
`jj git init` also contains a `.git` directory, so git recognizes it too.
To use jj there, put `jj` before `git`:

```lisp
(custom-set-variables
 '(git-gutter:handled-backends '(jj git)))
```

With jj, the signs show the changes of the working-copy commit, that is,
the difference from its parent `@-`. `git-gutter:set-start-revision`
takes a jj revision, such as `@--`.

### Updates hooks

diff information is updated at hooks in `git-gutter:update-hooks`.

```lisp
(add-to-list 'git-gutter:update-hooks 'focus-in-hook)
```

### Disabled modes

If you use `global-git-gutter-mode`, you may want some modes to disable
`git-gutter-mode`. You can make it by setting `git-gutter:disabled-modes`
to `non-nil`.

```lisp
;; inactivate git-gutter-mode in asm-mode and image-mode
(custom-set-variables
 '(git-gutter:disabled-modes '(asm-mode image-mode)))
```

Default is `nil`.

### Show signs at gutter by visual lines

Emacs folds long line if `truncate-lines` is `nil`. If `git-gutter:visual-line` is
non-nil, `git-gutter` puts sign by visual lines.

```lisp
(custom-set-variables
 '(git-gutter:visual-line t))
```

Default bahavior is that signs are put by logical lines.
value of `git-gutter:visual-line` is `nil`.

### Show Unchanged Information

![Screenshot of highlighting unchanged lines](image/git-gutter-unchanged.png)

`git-gutter.el` can view unchanged information by setting `git-gutter:unchanged-sign`.
Like following.

```lisp
(custom-set-variables
 '(git-gutter:unchanged-sign " "))
(set-face-background 'git-gutter:unchanged "yellow")
```

Default value of `git-gutter:unchanged-sign` is `nil`.

### Show staged changes

With git, `git-gutter.el` can mark lines whose changes are staged, that
is, already in the index, with their own sign and face. Set
`git-gutter:staged-sign`:

```lisp
(custom-set-variables
 '(git-gutter:staged-sign "*"))
(set-face-foreground 'git-gutter:staged "cyan")
```

A line that is staged and then changed again shows the modified sign.
`git-gutter:stage-hunk` and `git-gutter:revert-hunk` do nothing on a
staged hunk, and `git-gutter:statistic` does not count it.

Staged signs cost a second `git diff` process on every update. They are
not shown when `git-gutter:start-revision` is set, and live updating
(`git-gutter:update-interval` above 0) removes them until the next
update, for example when you save the buffer.

Default value of `git-gutter:staged-sign` is `nil`.

### Show a separator column

![Screenshot of showing separator between buffer and gutter](image/git-gutter-separator.png)

`git-gutter.el` can display an additional separator character at the right of the changed
signs. This is mostly useful when running emacs in a console.

```lisp
(custom-set-variables
 '(git-gutter:separator-sign "|"))
(set-face-foreground 'git-gutter:separator "yellow")
```

Default value of `git-gutter:separator-sign` is `nil`.

Please set `git-gutter:always-show-separator` to non-nil, if you want to show
separator always.

### Theming the gutter column background

Many modern themes — for example the built-in `modus-operandi` and
`modus-vivendi` (see https://github.com/protesilaos/modus-themes) — give the
line-number column a background color that differs from the main buffer
background.  git-gutter places its change indicators in that same left-margin
area, so when a theme colors the line numbers, the gutter should share that
background for the column to look uniform.

git-gutter uses a dedicated face for each type of change: `git-gutter:added`
for added lines, `git-gutter:modified` for modified lines, and
`git-gutter:deleted` for deleted lines.  On those rows, the sign character
configured under [Look and feel](#look-and-feel) (e.g. `git-gutter:added-sign`)
is drawn in the foreground color of the corresponding face, against that face's
background color.

How the *remaining* rows — those with no changes — get their background
depends on your Emacs version.

#### Emacs 31.1 and later: use the built-in `margin` face

Emacs 31.1 introduced a new basic face called `margin` (see
[bug #80693](https://debbugs.gnu.org/cgi/bugreport.cgi?bug=80693)).  The
display engine fills every empty cell in the left and right window margins
with this face's background.  Content written into the margin (such as a
git-gutter sign) is drawn with its own face, but where that face does not
specify a background of its own, it inherits from the `margin` face. So,
configuring `margin` once yields a visually uniform gutter column background,
without any per-package further customization.

Note that the line-number area is a separate display column with its own
face (`line-number`); the `margin` face does not affect it.  Most users will
want the two backgrounds to match visually, when the line numbers are displayed.
This is something themes can arrange and the example below does explicitly.
The `margin` face was added in May 2026, so it will take time before third-party
themes ship explicit support — until then, customizing it yourself is the way to go.

To match the line-number column without hardcoding a color:

```lisp
(defun my/margin-update-face ()
  (let ((bg (face-background 'line-number nil t)))
    (when bg
      (set-face-background 'margin bg))))

(add-hook 'enable-theme-functions (lambda (&rest _) (my/margin-update-face)))
(my-margin-update-face)
```

With this in place, you do **not** need to set `git-gutter:unchanged-sign` or
`git-gutter:always-show-separator` just to fill the gutter background — and
on large files you should actively *avoid* them for that purpose, because
each requires git-gutter to install an overlay on every line of the buffer.
That cost becomes prohibitive on files with tens of thousands of lines (e.g.
Emacs' own `xdisp.c`); the `margin` face approach moves the work to the C
display loop, where it costs nothing per line.

If you want a visual gap between the change indicator and the buffer text,
the right approach on 31.1+ is to widen the gutter — for example
`(setq git-gutter:window-width 2)` — and let the `margin` face fill the
extra column for free.  `git-gutter:unchanged-sign` and
`git-gutter:separator-sign` retain their original meaning only when you
actually want a visible character drawn on every unchanged line.

#### Emacs 30.x and earlier: fill via git-gutter's own faces

Before the `margin` face existed, an unwritten margin cell fell back to the
default frame or terminal background.  git-gutter had no way to influence
cells it did not render into, so a uniform gutter background required filling
those cells via git-gutter itself, using `git-gutter:unchanged` (when
`git-gutter:unchanged-sign` is set) or `git-gutter:separator` (when
`git-gutter:always-show-separator` is non-nil).

**Important gotcha:** `git-gutter:window-width` reserves space for the gutter
column in every buffer, but on unchanged rows nothing is written into that space
unless one of the two signs above is configured.  A cell that is reserved but
never written falls back to the default frame or terminal background — so
setting a background color on `git-gutter:unchanged` or `git-gutter:separator`
has no visible effect unless the corresponding sign is also set (even a single
space `" "`).  Once a sign is in place, those two faces control the background
of every cell not covered by a diff sign, making them the key to a visually
uniform column.

To keep the gutter background in sync with the active theme without hardcoding
a color, derive it from the `line-number` face:

```lisp
(defun my-git-gutter-update-faces ()
  (let ((bg (face-background 'line-number nil t)))
    (when bg
      ;; All gutter cells share the same background as the line-number column.
      (dolist (face '(git-gutter:added git-gutter:modified git-gutter:deleted
                                       git-gutter:unchanged git-gutter:separator))
        (set-face-background face bg))
      ;; Make unchanged and separator invisible by matching foreground to background.
      (dolist (face '(git-gutter:unchanged git-gutter:separator))
        (set-face-foreground face bg)))))

;; Re-run after every theme change (Emacs 29+).
(add-hook 'enable-theme-functions (lambda (&rest _) (my-git-gutter-update-faces)))
(my-git-gutter-update-faces)
```

#### Recommendation for theme designers

On Emacs 31.1+, themes should set the background of the `margin` face —
typically matching `line-number`'s background, or a related accent.  This
single setting covers every margin cell in every buffer.

For backward compatibility with Emacs ≤30.x, themes that include explicit
support for git-gutter should additionally set the background of
`git-gutter:unchanged` and `git-gutter:separator` to the same color.  Leaving
these backgrounds unspecified is the most common cause of a broken-looking
gutter column on those older Emacs versions: an empty stripe drawn in the
frame's default background, mismatched against the line-number column.

### Hide gutter if there are no changes

Hide gutter when there are no changes if `git-gutter:hide-gutter` is non-nil.
(Default is nil)

```lisp
(custom-set-variables
 '(git-gutter:hide-gutter t))
```

### Pass option to 'git diff' command

You can pass `git diff` option to set `git-gutter:diff-option`.

```lisp
;; ignore all spaces
(custom-set-variables
 '(git-gutter:diff-option "-w"))
```

### Don't ask whether commit/revert or not

`git-gutter.el` always asks you whether commit/revert or not. If you don't want,
please set `git-gutter:ask-p` to `nil`.

```lisp
;; Don't ask me!!
(custom-set-variables
 '(git-gutter:ask-p nil))
```

### Log/Message Level

```lisp
;; Don't need log/message.
(custom-set-variables
 '(git-gutter:verbosity 0))
```

Default value is 4(`0` is lowest, `4` is highest).

### Run hook

Run hook `git-gutter-mode-on-hook` when `git-gutter-mode` is turn on, and
run hook `git-gutter-mode-off-hook` when `git-gutter-mode` is turn off.

## Statistic

`git-gutter.el` provides some statistic API. This is useful for knowing how much
code you changed etc. To display them in mode-line is also useful.

#### `(git-gutter:buffer-hunks)`

Count unstaged hunks in current buffer.

#### `(git-gutter:all-hunks)`

Count unstaged hunks in all buffers

#### `(git-gutter:statistic)`

Return statistic unstaged hunks in current buffer. Return value is dot-list.
First element is total added lines, second element is total deleted lines.

## See Also

### [GitGutter](https://github.com/jisaacks/GitGutter)

GitGutter is Sublime Text plugin.

### [vim-gitgutter](https://github.com/airblade/vim-gitgutter)

Vim version of GitGutter

### [diff-hl](https://github.com/dgutov/diff-hl)

`diff-hl` is similar tool based on `vc`.

### [git-gutter-plus](https://github.com/nonsequitur/git-gutter-plus)

Fork of `git-gutter.el`. Some features which are not provided `git-gutter.el` provides.
However git-gutter-plus updates diff information synchronously.

### [git-gutter-fringe](https://github.com/emacsorphanage/git-gutter-fringe)

An add-on to `git-gutter.el` that draws the signs in the fringe instead
of the margin, so it works only in graphical frames. It is a separate
package in the Emacs orphanage, last changed in 2021, and is not
maintained with this fork; it shows no staged signs.

[melpa-link]: http://melpa.org/#/git-gutter
[melpa-stable-link]: http://stable.melpa.org/#/git-gutter
[gh-actions-link]: https://github.com/alberti42/fork-git-gutter/actions
[melpa-badge]: http://melpa.org/packages/git-gutter-badge.svg
[melpa-stable-badge]: http://stable.melpa.org/packages/git-gutter-badge.svg
[gh-actions-badge]: https://github.com/alberti42/fork-git-gutter/actions/workflows/test.yml/badge.svg
