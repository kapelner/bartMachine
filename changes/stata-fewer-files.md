# Stata: the package installs again (99 files, of at most 100)

## FINISHED: 2.5.0
- [x] Stata: the package that a release publishes could not be installed. StataNow 19.5 refuses a package of more than 100 files with "package file too
      long", r(640); the lines `f` count and the plugin of the user's computer, not the plugins of other computers, the `h` line or `d` lines (measured
      with packages of 95 to 107 files; the 108 noted before counted all lines `f`, `g` and `h`). `stata/bartmachine.pkg` had exactly 100, and
      `scripts/place_stata_package.sh` adds the licenses' help file, 101, which the tests in Stata did not include. The three helper programs are now one
      file, `_bartmachine_run.ado` (`_bartmachine_run load` replaces `_bartmachine_load`), so 99 are installed; no command, option or help file
      changed. `test_static.py` counts what a release installs and `place_stata_package.sh` refuses to build more than 100.

## ROADMAP
- 2.5.0, "GPU backend: what is left": replace the item "Stata installs at most 108 files ..." by: "Stata's `net install` takes at most 100 files, and the
  package has 99. A command needs an ado file of its own, and `help <command>` a help file of its own (Stata reads help aliases only from its own
  folder), so one more command fits only without its own help file. Decide before the next command: a second package for the do-files and the vignette
  (3 files), or for a group of commands with their help files. `help bart_machine_gpu_status` and `help bart_machine_gpu_devices` find nothing
  now: they are described in `help set_bart_machine_gpu`."
