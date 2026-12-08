# Formatting and linting

After editing files, run `make fix` (see "Development" in README.md). It reindents the elisp files,
formats every other file with dprint, and lints the JavaScript with `deno lint`, applying automatic
fixes. Fix any lint errors it reports.

# Reloading changes in Emacs

After committing a change to the config, reload it in the live Emacs, so it takes effect without a
restart.

* Run `make reload`, which reloads the files changed by the last commit, or `make reload FILES='a
  b'`.
  * It compiles elisp/, then loads the changed files into both Emacs instances which run this
    config: the code editor's default server, and Org.app's emacs-yak (see init.el).
  * It re-runs the major mode in each file's buffers which use a mode a changed file defines, so
    changed font-lock keywords take effect.
  * scripts/reload.el explains what it does with each kind of file.
* When it warns that a defvar is stale, its value was computed from code the change altered.
  * If the variable holds no state, rerun with `RESET=name` to reset it.
  * If it holds state, say so, since the change may need a restart.
  * Prefer `defconst` for values derived from code, such as font-lock keywords, so that reloading
    refreshes them.
* For init.el, evaluate only the forms you changed, in both instances.
  * Reloading the whole file reruns its package setup and modes, and its `setq`s undo settings
    changed by hand during the session.
* Say when a change needs a restart instead, such as early-init.el, or package versions.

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
