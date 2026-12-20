See [90-backlight.rules][] for the backlight rule.

To apply these rules, run `sudo ./apply.sh`.

## `99-cpu-governor.rules`

Re-applies the stored CPU governor mode (performance / powersave / auto) on
AC plug and unplug, via `~/env/system/scripts/cpu-governor-apply.sh`. See that
script's header, and `~/env/system/polkit-rules/60-cpu-governor.rules` for why root
is allowed to drive power-profiles-daemon with no login session.
