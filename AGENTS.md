# Formatting and linting

After editing files, run `make fix` (see "Development" in README.md). It reindents the elisp files,
formats every other file with dprint, and lints the JavaScript with `deno lint`, applying automatic
fixes. Fix any lint errors it reports.

# Reloading changes in Emacs

After committing a change to the config, reload it in the live Emacs, so it takes effect without a
restart.

* Reload it in both of the Emacs instances which run this config.
  * The code editor runs the default server: `emacsclient -e`.
  * Org.app runs a server named emacs-yak (see init.el): `emacsclient -s emacs-yak -e`.
* For files in elisp/, run `make compile`, then load each changed file without its suffix:
  `emacsclient -e '(load "/Users/phil/projects/emacs-config/elisp/foo")'`.
  * `load-prefer-newer` then loads the fresh .elc.
  * Loading the .el over a compiled .elc adds a second copy of every lambda the file puts on a hook
    or advice.
* For init.el, evaluate only the forms you changed.
  * Reloading the whole file reruns its package setup and modes, and its `setq`s undo settings
    changed by hand during the session.
* When a change alters a mode's font-lock keywords, re-run the major mode in each buffer which uses
  them, e.g. `(markdown-lite-mode)`.
  * Turning a minor mode off and on doesn't clear the old keywords.
    * `font-lock-remove-keywords` removes only the keywords' new value, leaving the old ones in the
      buffer.
* Say when a change needs a restart instead, such as a changed `defvar` default, early-init.el, or
  package versions.

# Emacs experiments

Never run experiments, repros, or profiling in my live Emacs instances (the default `emacsclient`
socket, and Org.app's `emacs-yak`). `emacsclient -e` blocks its event loop, freezing the UI, and
even light calls switch buffers or force redisplay. Reading a variable's value is fine.

Instead, use a throwaway daemon and tear it down when done:

    /opt/homebrew/bin/emacs --daemon=scratch
    emacsclient -s scratch --eval '...'

A daemon never redisplays, so it can't reproduce problems with scrolling, jit-lock, or anything else
that runs during redisplay. For those, write the experiment as an elisp file and run it with
`scripts/gui-emacs.sh FILE.el`. It runs a -Q GUI Emacs in the background, then quits without saving
any state. Don't launch GUI Emacs any other way. A full init.el in a second Emacs prompts about my
desktop lock and can overwrite my desktop, recentf and savehist files.

# Emacs binary

Use `/opt/homebrew/bin/emacs`, never bare `emacs`: my shell defines an `emacs` function that runs
`open -a emacs` and `touch`es nonexistent paths into existence.
