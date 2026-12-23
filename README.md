# rowpaint

Read the manual:
[tuatara-editor.github.io/tuatara-rowpaint](https://tuatara-editor.github.io/tuatara-rowpaint/).

Paint the lines of any file, or text in them, in colours of your own, a text
colour and a ground given as `#RRGGBB`, as a reader marks a page. One of the
Tuatara project's packages, not part of the editor.

The colours are kept for you alone in Tuatara's state directory, by the
file's SHA-256 sum. A copy of the file anywhere shows the same colours. Edit
it in Tuatara and the colours move with the lines and text they are on; save
it and they are kept for the file as it is then. A file changed by another
program shows none. Painting writes nothing beside the file, and nothing is
ever written in a directory set as evidence. `C-c P` holds the painting
commands, and its manager (`C-c P m`) the numbered pairs of colours, every
file with colours kept, copying colours out and reading them in, and writing
a painted CSV as a spreadsheet. The manual says how colours are asked for,
where they are kept, how colours from outside are made readable and the
format of a file of colours.

## What it needs

- Tuatara 0.90.74 or later.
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
