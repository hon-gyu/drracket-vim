# drracket-vim

Vim keys for DrRacket, in the definitions and in the REPL. Works with Racket and Rhombus.

> [!WARNING]
> Slop

## Install

```sh
raco pkg remove drracket-vim-tool      # the older plugin; both at once would fight over keys
raco pkg install --link ./drracket-vim # from the folder that contains it
```

Restart DrRacket. `Edit > Vim Keys` switches it off and on.

## Settings

In the **Vim** tab of DrRacket's Preferences:

- **Use Vim keys**
- **Switch tabs with Shift-H and Shift-L**: off by default, as Vim moves to the top and
  bottom of the screen with them.
- **Copy and paste (y, d, p) with the system clipboard**: off by default, as in Vim, where
  `"+y` and `"+p` use it. When on, `"_d` deletes without touching the clipboard. `:set clipboard=unnamed` and
  `:set clipboard=` change the same setting.

## What works

- **Modes**: normal, insert, visual (`v`), visual line (`V`)
- **Operators**: `d c y > < = gu gU g~`, with any count, motion or text object
- **Motions**: `h j k l w W b B e E ge gE 0 ^ $ g_ _ + - | { } % gg G H M L f F t T ; ,`,
  `/ ? n N * #`, marks (`ma`, `` `a ``, `'a`, ` `` `)
- **Text objects**: `i`/`a` with `w W p " ' `` ` `` ( ) b [ ] { } B < >`
- **Editing**: `i a I A o O x X s S C D Y r ~ J gJ p P u Ctrl-r . gv gi`
- **Registers**: `"a`–`"z` (`"A` appends), `"0`–`"9`, `"-`, `"_`, and `"+` for the clipboard
- **Scrolling**: `Ctrl-d u f b e y`, `zt zz zb`
- **Surround**: `ysiw)`, `yss)`, `cs"'`, `ds(`, and `S)` in visual mode. An opening paren adds spaces inside.
- **Comments**: `gcc`, `gc` with a motion or selection; `;;` in Racket, `//` in Rhombus
- **DrRacket**: `gd` jumps to the definition, `gt` `gT` switch tabs, Enter in the REPL runs the expression
- **Windows**: `Ctrl-h j k l` (or `Ctrl-w` and `h j k l w`) move between the definitions and
  the REPL; `Ctrl-j` opens a hidden REPL
- **Commands**: `:w :q :wq :x :noh :42 :$`
- **Insert mode**: `Ctrl-w`, `Ctrl-u`, `Ctrl-r` and a register

Good to know:

- In Racket a word is an identifier, so `w` crosses `foo-bar` in one step. In Rhombus it does not.
- `Y` is `y$`, as in Neovim.
- `=` uses DrRacket's own indentation.

Not there yet: macros, visual block, `R`, `:s`, jump list, sentences.

## How it is made

`private/engine.rkt` is vim without any GUI. It edits through the interface in
`private/buffer.rkt`, which has two implementations: a string, for tests, and a
DrRacket editor, in `private/editor.rkt`. `private/parse.rkt` turns keys into
commands and `private/motion.rkt` finds where motions and text objects lead.
`tool.rkt` plugs it all into DrRacket.

```sh
raco test .                                # the tests
racket tests/compare-vim.rkt 5000 1 1      # random commands, compared with the real vim
```

`compare-vim.rkt` takes how many cases, a random seed, and the most commands per case.
