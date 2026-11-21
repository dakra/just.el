# Utilities for working with just

Run and inspect [just](https://github.com/casey/just) recipes from Emacs.

## Commands

- `just-dispatch`: a transient menu with `just` options (dry run,
  `--yes`, `--no-deps`, `--set VAR VALUE`, ...) for running recipes, and
  commands to list, show and format recipes.
- `just-run`: select a recipe and run it in a compilation buffer.  When
  the recipe takes parameters, a second prompt reads the arguments and
  shows the recipe's signature, e.g.
  `just build [--release] [-w|--with WITH] [target=debug] [rest...]:`.
  Each recipe has its own argument history.  With a prefix argument,
  open `just-dispatch` instead.
- `just-rerun`: rerun the last recipe of the current project.
- `just-list`, `just-usage`, `just-show`: show `just --list`,
  `--usage` or `--show` output.
- `just-format`: format the justfile with `just --fmt`.
- `just-find-project-file`: open the justfile.

Recipes from modules (`mod foo`) are offered as `foo::recipe`.

Recipes that ask for confirmation (`[confirm]`, also in a dependency)
run in an interactive buffer so you can answer the prompt.  The `-y`
switch in `just-dispatch` confirms them up front.

Recipes with `[no-cd]` run in the current directory.

## Setup

```elisp
(use-package just
  :bind ("C-c j" . just-run))
```

`just-command-map` holds the commands under single keys, for use with
`:bind-keymap`.  To keep argument history across sessions:

```elisp
(add-to-list 'savehist-additional-variables 'just-arguments-history)
```
