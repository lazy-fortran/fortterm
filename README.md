# fortterm

A terminal emulator written in Fortran on [FortUI](https://github.com/lazy-fortran/fortui).
It shows images from the kitty graphics protocol and from sixel strings, so
tools such as `chafa`, `kitten icat`, tmux (with sixel) and FortUI's own
terminal applications draw real pixels. It runs in a window on the GPU
(Vulkan) or inside another terminal, and it takes the command line of
xfce4-terminal, so XFCE can use it as its terminal emulator. At run time the window needs X11
(libxcb) and a Vulkan driver.

```sh
sh install.sh                    # ~/.local/bin/fortterm, desktop entry, XFCE helper; needs gfortran and fpm
fortterm                         # the login shell
fortterm -x htop                 # a program with its arguments
fortterm -e "ls -l | less" -H    # a command line; keep the window open
fortterm --working-directory=DIR --font-size=12 --colors=light --maximize
```

Keys: Ctrl+Shift+C copies the selection, Ctrl+Shift+V pastes, Ctrl+Shift+T
opens a tab, Ctrl+Shift+W closes it, Ctrl+Shift+Left/Right switch tabs,
Ctrl+Shift+= and Ctrl+Shift+- change the text size, the wheel and Shift+Page
Up/Down move through the scrollback. The window takes the title the program
sets. URLs are underlined under the pointer and Ctrl+click opens them, also
inside tmux. Selecting copies to the primary selection (middle-click pastes);
Shift selects even when a program takes the mouse; programs such as tmux can set
the clipboard (OSC 52), but not read it.

Keys follow the X server's layouts, also a second layout, and the Compose
sequences of the locale: a dead key before a space types the plain
character (`'` space gives `'`), and a dead key before a letter it does not
compose with types both.

To make it XFCE's terminal, choose fortterm under Settings > Default
Applications > Utilities > Terminal Emulator after `sh install.sh`.

fortterm takes font, colours, cursor and window size from your xfce4-terminal
settings (xfconf, else `terminalrc`), and draws the text as xfce4-terminal does,
pixel for pixel; command-line options override them.

Chinese, Japanese and Korean, emoji (also flags, skin tones and joined ones) and
the icons of Nerd Fonts work with every font, a DOS font too: they come from the
installed fonts, such as `noto-fonts-cjk`, `noto-fonts-emoji` and
`ttf-nerd-fonts-symbols`, and are fitted into the cells.

Each launch opens a window with its own process. Closing the window ends that
process. `FORTTERM_TIMING=1` prints startup timings.

Everything is Fortran on FortUI: the terminal engine, the images and the
drawing; it shows 400 MB of coloured text in about 3 s, as fast as `cat` and
the kernel deliver it.

## Dependencies and licences

fortterm is MIT licensed ([LICENSE](LICENSE)).

| Needs | Licence |
|---|---|
| FortUI (fetched by fpm) | MIT |
| at run time, opened rather than linked: libxcb, the Vulkan loader and a Vulkan 1.3 driver | MIT; Apache-2.0; the driver's |
| at run time, for keyboard layouts and Compose sequences: libxkbcommon, libxkbcommon-x11, libxcb-xkb | MIT |
