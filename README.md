# pom

A simple pomodoro timer for the terminal, in the spirit of the old
[tomato timer](https://www.toptal.com/project-managers/tomato-timer).

Pomodoros run for 25 minutes, short breaks for 5, and long breaks for
10. The terminal bell rings when a timer runs out, so tmux will flag
the window if it's in the background.

## Keys

* `p`: start a pomodoro
* `s`: start a short break
* `l`: start a long break
* `space`: start or stop the timer
* `r`: reset the timer
* `q`: quit

## Running

```
$ nix run
```

or, to build in a development shell:

```
$ nix develop
$ cabal run
```
