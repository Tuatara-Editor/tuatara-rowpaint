# rowpaint

Read the manual at
<https://tuatara-editor.github.io/tuatara-rowpaint/>.

Paint the lines of any file, or text in them, in colours of your own, a text
colour and a ground given as `#RRGGBB`, as a reader marks a page. One of the
Tuatara project's packages, not part of the editor.

The colours are kept for you alone in Tuatara's state directory, by the
file's SHA-256 sum. A copy of the file anywhere shows the same colours. Edit
it in Tuatara and the colours move with the lines and text they are on; save
it and they are kept for the file as it is then. A file changed by another
program shows none. Painting writes nothing beside the file,
and nothing is ever written in a directory set as evidence
(`*evidence-directories*`). A file of colours beside it, `NAME.rowpaint`, is
read as data when the state directory has none.

| Key              | What it does                                    |
|------------------|-------------------------------------------------|
| `C-c P p`        | Paint the selected text or lines, or this line  |
| `C-c P 1` to `9` | Paint them with a numbered pair of colours      |
| `C-c P c`        | Clear the selected text or lines, or this line  |
| `C-c P C`        | Take the colours off every line, after asking   |
| `C-c P t`        | Hide the colours of this buffer, or show them   |
| `C-c P l`        | List the painted lines and text, go to one      |
| `C-c P m`        | The manager: pairs, and every file with colours |

Copying colours out and reading them back, and writing a CSV file as a
spreadsheet, are keys of the manager (`C-c P m`), or `M-x rowpaint-export`,
`rowpaint-import`, `rowpaint-export-xlsx` and `rowpaint-export-ods`.

Only what is shown is painted or cleared: lines a search filter or a fold
hides are left as they are. The manual says how colours are asked for, where
they are kept, and the format of a file of colours.

## Numbered pairs of colours

`C-c P 1` to `C-c P 9` paint with a pair of colours at one key: as standard
1 is red text, then green, orange, blue and purple text, bright and made for
a dark theme (set pairs of your own on a light one), 6 white on blue, 7 white
on violet, 8 black on amber and 9 white on rust. A file can have pairs of its
own, which travel with its colours: give them in the manager (`C-c P m`),
where each pair is shown painted, with where it comes from (this file, the
file beside it, the setting) and how many lines it paints. The manager also
lists every file whose colours are kept, to open one, copy its colours out or
forget them.

To set your own pairs, add to your init file, after the `load-package` line:

```lisp
(setf *rowpaint-presets* '((1 "#ff0000" "#000000")
                           (2 "#000000" "#ff0000")
                           (3 "#ffffff" nil)))
```

Each entry is a digit from 1 to 9, a text colour and a ground, written
`#RRGGBB`; `nil` leaves that colour as the line has it. A setting with a
mistake in it is said when you use it, and nothing is painted with it.

The standard pairs are written as colours, not as faces of your theme. They
are paint you choose for your own lines, and so they stay the same in every
theme, while the editor's own faces follow the theme.

A file of colours from outside (one beside the file, or one you read in)
cannot hide a line: a pair of its colours under 3:1 keeps its ground and has
its text drawn in your theme's text or ground colour, and rowpaint says how
many it made readable. The colours of a file beside the file are judged again
when you change theme. One in more than 256 colours has them rounded to the
nearest of 4,096, as the terminal rounds a program's colours.

## What it needs

- Tuatara 0.90.65 or later.
- Nothing else.

## Installing it, step by step

1. **Open your init file**: in Tuatara press `C-x C-f`, type
   `~/.config/tuatara/init.lisp` and press `RET`.
2. **Add this line** to it:

   ```lisp
   (load-package "rowpaint"
                 :source "https://github.com/Tuatara-Editor/tuatara-rowpaint")
   ```

3. **Save** with `C-x C-s`, **quit** with `C-x C-c`, and **start Tuatara
   again**. Answer `y` when it asks whether to load rowpaint; it asks once.
4. **Check it**: open a file, put the cursor on a line and press `C-c P p`.

## On a machine without internet

Tuatara compiles the package itself, so only fetching it needs the internet.
On a machine with internet:

```sh
git clone https://github.com/Tuatara-Editor/tuatara-rowpaint
git -C tuatara-rowpaint verify-commit HEAD
```

The second command checks who signed the last commit.

Copy the directory to the other machine, for instance to
`~/tuatara-packages/tuatara-rowpaint`, and name it in the init file:

```lisp
(load-package "rowpaint" :source "~/tuatara-packages/tuatara-rowpaint")
```

Carrying over the compiled files as well, so the other machine skips the
compiling, is in Tuatara's manual, chapter 19, "On a machine without
internet".

## Licence

GPL-3.0-or-later; see `LICENSE` at the top of this repository.

## Working on it

```sh
tools/test.sh
```

runs its tests against a Tuatara source tree: `../tuatara` beside this
repository, or `../../tuatara` beside the directory it is in, unless
`TUATARA_SOURCE` names another. How a package is laid out and which of
Tuatara's names it may use are in Tuatara's
[HACKING.org](https://github.com/Tuatara-Editor/tuatara/blob/main/HACKING.org);
bug reports, ideas and how changes are made in
[CONTRIBUTING.md](CONTRIBUTING.md). The manual's source is in `doc/manual/`;
`tools/manual-html.sh` in a Tuatara tree, given this repository's directory,
makes its pages.
