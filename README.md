# Artix Dotfiles

Artix Linux (OpenRC) dotfiles managed with **GNU Stow**.

- **WM:** Hyprland (Wayland), configured in `hyprland.lua`
- **Bar:** Waybar (`hyprland.jsonc` + `hyprland-style.css`)
- **Shell:** zsh, tmux, foot
- **Deploy:** one top-level directory = one stow package

---

## Install

### Phase 1 — Inside `artix-chroot`

```bash
curl -fsSL https://raw.githubusercontent.com/veasman/.dotfiles/master/bootstrap/arch/pre-install.sh | bash
```

Creates the user, generates an SSH key, and clones dotfiles.

### Phase 2 — After reboot and login

```bash
~/.dotfiles/bootstrap/arch/install.sh
```

Or:

```bash
cd ~/.dotfiles
make install
```

Dry run:

```bash
make dry-run
```

The installer backs up any conflicting user files to
`~/.dotfiles-backup/<timestamp>-<package>/` before stowing.

---

## Stow layout

Each top-level directory is a package; files inside mirror `$HOME`.

```bash
stow -v -R -t "$HOME" <package>     # deploy / refresh one package
```

Packages currently deployed:

```
claude  floorp  fonts  foot  fuzzel  git  glances  gtk  hermes
hyprland  lf  nvim  opencode  paru  pmux  scripts  shell  sunshine
tmux  xdg
```

Notes:

- `scripts/.local/bin` and `hyprland/.local/bin` are both stowed into
  `~/.local/bin`. Hyprland helpers are no longer symlinked manually.
- Runtime state (`~/.local/{state,cache,share}`) lives outside the repo.
  Only config files belong in stow packages.
- FiraCode Nerd Font is installed via `ttf-firacode-nerd`; TTF blobs are
  not committed.
- The FreeLLMAPI key lives at `~/.config/freellmapi/key` (mode `600`) and
  is referenced from `opencode.json` with `{file:~/.config/freellmapi/key}`.

---

## Common commands

```bash
make reload-waybar      # restart Waybar (picks up config/CSS changes)
hyprctl reload          # reload Hyprland bindings/window rules
```

`mod+shift+r` reloads Hyprland, re-applies monitor profiles, fixes
stranded windows, and restarts Waybar.

---

## Waybar modules

The Hyprland bar is `hyprland/.config/waybar/hyprland.jsonc`. Custom
modules live in `scripts/.local/bin`:

- `waybar-network` — Wi-Fi/Ethernet + bandwidth
- `hermes-usage` — LLM usage
- `hermes-audio` — PipeWire volume/mute
- `waybar-disk` — root filesystem used/total, warn/critical thresholds

After changing Waybar config, CSS, or a module script, run
`make reload-waybar` or press `mod+shift+r`.
