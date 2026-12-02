# Formatting and linting

After editing files, run `make fix` (see "Development" in README.md). It reindents the elisp files,
formats every other file with dprint, and lints the JavaScript with `deno lint`, applying automatic
fixes. Fix any lint errors it reports.

# Reloading changes in Emacs

After committing a change to the config, reload it in the live Emacs, so it takes effect without a
restart.

* For files in elisp/, run `make compile`, then load each changed file without its suffix:
  `emacsclient -e '(load "/Users/phil/projects/emacs-config/elisp/foo")'`.
  * `load-prefer-newer` then loads the fresh .elc.
  * Loading the .el over a compiled .elc adds a second copy of every lambda the file puts on a hook
    or advice.
* For init.el, evaluate only the forms you changed.
  * Reloading the whole file reruns its package setup and modes, and its `setq`s undo settings
    changed by hand during the session.
* Say when a change needs a restart instead, such as a changed `defvar` default, early-init.el, or
  package versions.
