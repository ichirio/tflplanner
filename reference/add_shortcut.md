# Make a shortcut that starts tflplanner

Makes the shortcuts that start tflplanner in the browser with a double
click, without R or RStudio open:

## Usage

``` r
add_shortcut(
  port = NULL,
  desktop = TRUE,
  start_menu = TRUE,
  update = FALSE,
  ask = interactive()
)

remove_shortcut(launcher = TRUE, ask = interactive(), xy = NULL)
```

## Arguments

- port:

  The port the app runs on. `NULL` keeps the setting
  (`setup_tflplanner(port = )`, default 7470); a number is saved as the
  setting.

- desktop:

  Make the desktop shortcut (Windows).

- start_menu:

  Make the Start menu entries (Windows).

- update:

  Also make "update and launch" (`FALSE` by default: tflplanner is never
  updated unless you ask – with this shortcut, made when
  `update = TRUE`, or
  [`update_tflplanner()`](https://ichirio.github.io/tflplanner/reference/update_tflplanner.md)).

- ask:

  Ask before making them. `FALSE` makes them without asking (scripts);
  outside an interactive session nothing is made unless `ask = FALSE`.

- launcher:

  Also remove the launcher files tflplanner keeps.

- xy:

  The R version whose shortcut to remove, like `"4.4"` (for an R that is
  not installed any more); `NULL` is the R this runs in, and `"all"`
  every R's.

## Value

The shortcuts made, invisibly.

## Details

The shortcut is named for the R it is made in: in R 4.6.1 it is
"tflplanner (R 4.6)". Each R `x.y` has its own shortcut and launcher
folder, so several can stand side by side; running `add_shortcut()`
again in the same `x.y` replaces that one. The shortcut named just
"tflplanner" (made before the R version was in the name) is replaced.

- **Windows**: "tflplanner (R 4.6)" on the desktop and in the Start
  menu, and "tflplanner (R 4.6) - Update and launch" in the Start menu.
  To pin tflplanner to the taskbar, right-click it in the Start menu and
  choose *Pin to taskbar* (Windows does not let a program do it).

- **macOS**: `tflplanner (R 4.6).app` and
  `tflplanner (R 4.6) (update).app` in `~/Applications`.

- **Linux**: a `tflplanner-R4.6.desktop` menu entry in
  `~/.local/share/applications`, with an *Update and launch* action.

A shortcut runs a small launcher that tflplanner keeps in
`tools::R_user_dir("tflplanner", "config")`, in a folder for the R `x.y`
(`launcher-R4.6`), with a `launcher.conf` that remembers the R it was
made in. The launcher looks for R each time it starts, and never uses
another `x.y`: first the remembered R (when it is that `x.y`); then the
newest R of the same `x.y` (on Windows `R-x.y.*` under
`C:\Program Files\R`, `%LOCALAPPDATA%\Programs\R` and beside the
remembered R; on macOS and Linux the usual install places); then the
first `Rscript` on the `PATH` of that `x.y`. When there is none, it says
so: install tflplanner in the R you will use and run `add_shortcut()` in
that R. So updating R within an `x.y`, or removing an older R, does not
break the shortcut, and it shows no console window. It starts the app,
and closing the browser stops it. When the port is taken:

- by this version of tflplanner, it opens that one;

- by another version, or a tflplanner that does not answer, it asks
  whether to stop that one and start again (an official run goes on by
  itself:
  [`run_batch()`](https://ichirio.github.io/tflplanner/reference/run_batch.md));

- by another program, it starts on the next free port.

Each start is noted in the launcher's `launcher.log`.
`remove_shortcut()` removes the shortcut of the R it runs in.

"Update and launch" first updates rtfreporter, tflspec and tflplanner
([`update_tflplanner()`](https://ichirio.github.io/tflplanner/reference/update_tflplanner.md),
on the channel last used), then starts the app; while an official run
goes on it does not update (the run has loaded the packages) and starts
the app as it is.

On Windows the shortcuts are written by a VBScript, and one it could not
write again by PowerShell: security software may stop a script from
writing to the desktop without a message. If neither can, the error says
how to allow it or to make the shortcut by hand.

## See also

`remove_shortcut()`,
[`launch_app()`](https://ichirio.github.io/tflplanner/reference/launch_app.md),
[`setup_tflplanner()`](https://ichirio.github.io/tflplanner/reference/setup_tflplanner.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# not run: writes a shortcut on your desktop and in the start menu
add_shortcut()
add_shortcut(port = 7480)
} # }
```
