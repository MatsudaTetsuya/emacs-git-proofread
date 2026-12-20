# git-proofread

Proofread your git changes in Emacs, side by side.

`M-x git-proofread` shows the committed version of the current file on
the left and the file itself on the right.  The left side is read-only;
the right side is your normal buffer, so you can fix what you find
while you read.

- Changed lines are highlighted on both sides, and the changed words
  within them are highlighted more strongly.
- Empty filler rows keep unchanged lines at the same height.
- Scrolling and the cursor stay in step between the two windows.
- The comparison is updated as you edit.
- A change can be reverted to the committed version with one key.

It needs only Emacs 29.1 or later and Git, and is tested on GNU/Linux
and Windows.

## Installation

Clone this repository and add it to your init file:

```elisp
(add-to-list 'load-path "/path/to/emacs-git-proofread")
(require 'git-proofread)
```

## Usage

Visit a file in a git repository and run `M-x git-proofread`.  The file
is compared with its version in `HEAD`; a file that is not committed
yet is compared with an empty buffer.

These keys work in the left window:

| Key | Command                       | Action                                           |
|-----|-------------------------------|--------------------------------------------------|
| `n` | `git-proofread-next-hunk`     | Move to the next change                          |
| `p` | `git-proofread-previous-hunk` | Move to the start of this or the previous change |
| `r` | `git-proofread-revert-hunk`   | Revert the change at point to the left version   |
| `g` | `git-proofread-refresh`       | Compare again now                                |
| `q` | `git-proofread-quit`          | End the comparison and restore the windows       |

No keys are bound in the right window, so that none of your own
bindings are hidden.  You can call the commands with `M-x`, or put the
same keys under a prefix of your choice:

```elisp
(keymap-set git-proofread-mode-map "C-c p" git-proofread-command-map)
```

With this, `C-c p n` moves to the next change.  If `repeat-mode` is
on, `n`, `p`, `r` and `g` can then be repeated without the prefix.

Running `M-x git-proofread` again starts the comparison over, for
example after a commit.  Killing either buffer also ends it.

## Customization

`M-x customize-group RET git-proofread RET` lists the options:

| Option                            | Default | Meaning                                                                                      |
|-----------------------------------|---------|----------------------------------------------------------------------------------------------|
| `git-proofread-update-delay`      | `1.0`   | Idle seconds after an edit before the comparison is updated; `nil` to update only with `g`   |
| `git-proofread-refine-max-tokens` | `1000`  | Largest change, in words and symbols per side, whose changed words are highlighted           |
| `git-proofread-git-executable`    | `"git"` | The git program to run                                                                       |

The faces `git-proofread-removed`, `git-proofread-added`,
`git-proofread-refine-removed`, `git-proofread-refine-added` and
`git-proofread-filler` set the colors.  The first four inherit from
the faces of `diff-mode`.

## Limitations

- The file is always compared with `HEAD`, so the repository needs at
  least one commit.
- Remote (TRAMP) files and binary files are not supported.
- During a comparison, the other windows of the frame are hidden and
  long lines are truncated instead of wrapped.
- On Windows, a file whose path has characters outside the system code
  page cannot be compared.

## License

GPL-3.0-or-later.  See [LICENSE](LICENSE).
