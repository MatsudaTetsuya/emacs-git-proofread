# git-proofread

Proofread your Git changes in Emacs, side by side.

`M-x git-proofread` shows the committed version of the current file on
the left and the file itself on the right.  The left side is read-only;
the right side is your normal buffer, so you can fix what you find
while you read.

- Changed lines are highlighted on both sides, with the changed words
  emphasized.
- Filler lines keep unchanged lines aligned.
- Scrolling and the cursor stay in sync between the two windows.
- The comparison updates as you edit.
- One key reverts a change to the committed version.

It needs only Emacs 29.1 or later and Git, and is tested on GNU/Linux
and Windows.

## Installation

Install it from this repository with the package manager built into
Emacs:

    M-x package-vc-install RET https://github.com/MatsudaTetsuya/emacs-git-proofread RET

On Emacs 30 or later, you can put this in your init file instead:

```elisp
(use-package git-proofread
  :vc (:url "https://github.com/MatsudaTetsuya/emacs-git-proofread"))
```

`M-x package-vc-upgrade` updates it later.

## Usage

Visit a file in a Git repository and run `M-x git-proofread`.  The file
is compared with its version in `HEAD`; a file that is not committed
yet is compared with an empty buffer.

These keys work in the left window:

| Key | Command                       | Action                                              |
|-----|-------------------------------|-----------------------------------------------------|
| `n` | `git-proofread-next-hunk`     | Move to the next change                             |
| `p` | `git-proofread-previous-hunk` | Move to the start of the current or previous change |
| `r` | `git-proofread-revert-hunk`   | Revert the change at point to the committed version |
| `g` | `git-proofread-refresh`       | Refresh the comparison                              |
| `q` | `git-proofread-quit`          | End the comparison and restore the windows          |

No keys are bound in the right window, so that none of your own
bindings are shadowed.  You can call the commands with `M-x`, or put
the same keys under a prefix of your choice:

```elisp
(keymap-set git-proofread-mode-map "C-c p" git-proofread-command-map)
```

With `repeat-mode` enabled, `n`, `p`, `r` and `g` can be repeated
without the prefix (for example, `C-c p n n`).

Running `M-x git-proofread` again restarts the comparison, for example
after a commit.  Killing either buffer ends the comparison.

## Customization

`M-x customize-group RET git-proofread RET` lists the options:

| Option                            | Default | Description                                                                                         |
|-----------------------------------|---------|-----------------------------------------------------------------------------------------------------|
| `git-proofread-update-delay`      | `0.2`   | Idle delay in seconds before the comparison updates after an edit; `nil` disables automatic updates |
| `git-proofread-refine-max-tokens` | `1000`  | Maximum tokens per side of a change for word-level highlighting; larger changes get none            |
| `git-proofread-git-executable`    | `"git"` | The Git program to run                                                                              |

To change the colors, customize the faces `git-proofread-removed`,
`git-proofread-added`, `git-proofread-refine-removed`,
`git-proofread-refine-added` and `git-proofread-filler`.  The first
four inherit from the faces of `diff-mode`.

## Limitations

- Comparing with other revisions is not supported yet: the file is
  always compared with `HEAD`, so the repository needs at least one
  commit.
- Remote (TRAMP) files and binary files are not supported.
- A comparison uses the whole frame, and `q` restores the previous
  window layout.  Meanwhile, long lines are truncated instead of
  wrapped.
- On Windows, a file whose path has characters outside the system code
  page cannot be compared.

## License

GPL-3.0-or-later.  See [LICENSE](LICENSE).
