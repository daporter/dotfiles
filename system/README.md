# system — Stow packages for root-owned `/` files

Packages here mirror the **system root (`/`)**, not `$HOME`. They hold
root-owned configuration under `/etc` (and similar) that GNU Stow manages by
symlinking with `--target=/` instead of the repo-wide `--target=$HOME`.

Because the repo's `.stowrc` pins `--target=$HOME`, these are kept in a separate
`system/` **stow directory** so a bare `stow <pkg>` from the repo root can never
accidentally symlink them into `~/etc/...`. Always deploy them explicitly with
`--dir=system --target=/`, as root (via `doas`).

> Safe here because `/home` is on the **root filesystem** — the symlink targets
> (under `/home/david/dotfiles`) are available as early as `/` itself. Do _not_
> use this pattern for boot-critical files if `/home` ever becomes a separate,
> late-mounted partition.

## Packages

- `samba/` — `/etc/samba/smb.conf` (standalone file server, private `[Photos]`,
  `[Music]` and `[Inbox]` LAN shares) and the `smb.service` drop-in requiring
  the `/mnt/media` mount. `[Inbox]` is the staging area phone sync apps write
  to; see _Samba accounts_ below for the user setup it needs.
- `archlinux/` — the `PostTransaction` pacman hooks
  (`/etc/pacman.d/hooks/{pacman-list,aur-list}.hook`) that regenerate the
  package manifests under `archlinux/.NO-STOW/`, plus `bat-cache.hook`, which
  rebuilds `~/.cache/bat` after a `bat` upgrade (a stale cache from an older
  version makes `bat` refuse to run while custom themes exist).
- `openssh/` — `/etc/ssh/sshd_config.d/10-local.conf`, the local `sshd` policy:
  public-key logins for `david` only, and only from the `192.168.1.0/24` home
  LAN. The authorized keys themselves are _not_ here — they are stowed from the
  `$HOME`-side `ssh/` package as `~/.ssh/authorized_keys`.
- `networkd/` — the `systemd-networkd` config in `/etc/systemd/network/`: the
  wired DHCP setup (`20-wired.network`) plus `20-wired.link`, which arms
  magic-packet Wake-on-LAN on the `r8169` NIC. Wi-Fi (`25-wireless.network`)
  and iPhone USB tethering (`30-iphone.network`) are fallbacks at a higher
  route metric, so the wire wins whenever it is up.
  **Deployed by copying, not stowing** — see below.
- `doas/` — `/etc/doas.conf`, the `doas` (opendoas) privilege rules. Includes a
  scoped `permit nopass david cmd /usr/bin/smbstatus` grant so the hypridle
  suspend guard (`~/.config/hypr/suspend-unless-active.sh`) can read Samba's
  root-only session state non-interactively. **Deployed by copying, not
  stowing** — see below.
- `i2c-dev/` — `/etc/modules-load.d/i2c-dev.conf`, loading the `i2c-dev` kernel
  module at boot so `ddcutil` can reach the monitor over DDC/CI (used by
  gammastep's `brightness-ddcutil` hook).

## Deploy

```sh
cd ~/dotfiles

# First time: remove the existing real files so Stow can place its symlinks
doas rm -f /etc/samba/smb.conf \
           /etc/systemd/system/smb.service.d/require-media-mount.conf

doas stow --dir=system --target=/ samba      # symlink into /etc
doas systemctl daemon-reload                 # pick up the drop-in
doas systemctl reload smb.service            # apply smb.conf

# After renaming/adding/removing files in a package, restow:
doas stow --dir=system --target=/ -R samba
```

### Samba accounts

Not stowable — this is system state, so it must be recreated by hand on a
rebuild. `security = user` with `passdb backend = tdbsam` maps each Samba
login onto a Unix account, so one has to exist even for people who never log
in. Deciana's phone uploads to `[Inbox]`, and nothing else:

```sh
doas useradd --system --no-create-home --shell /usr/bin/nologin deciana
doas smbpasswd -a deciana                    # Samba password only
```

`[Inbox]` sets `force user = david`, so her uploads land owned by `david` and
the `photo-ingest.service` user unit can file them. Her account has no shell,
no home directory, and no access to `[Photos]` or `[Music]`.

### `openssh/`

`/etc/ssh/sshd_config.d/` already holds Arch's `99-archlinux.conf`, so Stow
cannot fold the directory and will symlink just the one file into it:

```sh
cd ~/dotfiles

stow -R ssh                                    # ~/.ssh/authorized_keys
doas stow --dir=system --target=/ openssh      # /etc/ssh/sshd_config.d/
doas ssh-keygen -A                             # host keys, if none yet
doas sshd -t                                   # validate before enabling
doas systemctl enable --now sshd
```

The `ssh-keygen -A` step is only needed the first time. `sshd.service` pulls in
`sshdgenkeys.service` (which runs the same command) via `Wants=`, so starting
the daemon would generate the keys by itself — but `sshd -t` is a bare binary
invocation that bypasses systemd, and it exits with `no hostkeys available`
_before_ checking the config, so validation is useless until they exist.

Arch no longer ships an `sshd.socket`, so this is the plain `sshd.service`.
After editing `10-local.conf`, `doas systemctl reload sshd` — existing sessions
survive a reload, so a mistake that locks you out is still recoverable from the
session you already have open. Confirm the policy took with:

```sh
sshd -G | grep -iE 'allowusers|addressfamily|passwordauthentication'
```

Use `-G`, not `-T`: both dump the effective config, but `-T` also runs the `-t`
key sanity check, so it needs root _and_ pre-existing host keys. `-G` skips
that and runs fine as an ordinary user. Keep the `grep -i` — OpenSSH 10 prints
keywords in canonical CamelCase (`AllowUsers`), not the all-lowercase form
older versions emitted, so a lowercase pattern silently matches nothing.

### `networkd/` — copy, do **not** stow

`systemd-networkd` runs as the unprivileged `systemd-network` user with
`ProtectHome=yes` in its service sandbox, which masks `/home` entirely. It
therefore **cannot follow a symlink into `/home/david/dotfiles`** — stowed
`.network` files fail with `Failed to chase '…': Permission denied`, the links
are left `unmanaged`, and the machine boots with no DHCP lease and no route.
(The `.link` file is exempt only because _udev_, running as root, applies it —
not networkd.) So this package is deployed by **copying real files** into
`/etc/systemd/network/`, not by stowing:

```sh
cd ~/dotfiles

doas cp system/networkd/etc/systemd/network/* /etc/systemd/network/
doas systemctl restart systemd-networkd      # apply the .network changes

# Arm WoL now without a reboot (the .link is applied by udev on device add):
doas udevadm trigger --action=add /sys/class/net/eth0
```

Unlike the stowed packages, edits here are **not** live: after changing a file
in the repo, re-run the `cp` above and `restart systemd-networkd` (or
`udevadm trigger` for the `.link`) to redeploy. `networkctl status eth0` should
show a `Network File:` set and state `routable (configured)`.

> `eth0` above is this NIC's _current_ name, not a stable one. Because
> `20-wired.link` matches it and sets no `NamePolicy=`, it replaces
> `99-default.link` and udev never renames the device, so it keeps the kernel
> fallback `eth0` rather than its predictable name `eno1`. Config files
> therefore match it by **driver** (`20-wired.network`) or **subnet**
> (Samba's `interfaces=`) — never by name. Check the live name with
> `networkctl list` before using it in an ad-hoc command.

### `doas/` — copy, do **not** stow

opendoas refuses to use a `doas.conf` that isn't a **regular file owned by
root** and not writable by group/other — a Stow symlink into
`/home/david/dotfiles` (owned by `david`) fails that check, and a bad or
rejected `doas.conf` breaks privilege escalation entirely. So this package is
deployed by **copying** a real, root-owned `0400` file into place, and is
**validated before being relied on**:

```sh
cd ~/dotfiles

doas install -o root -g root -m 0400 \
     system/doas/etc/doas.conf /etc/doas.conf
doas -C /etc/doas.conf && echo "doas.conf OK"   # must print OK
```

Keep a **second root shell open** while replacing `doas.conf`, so a syntax error
that `doas -C` rejects is still fixable. Edits here are **not** live: after
changing the repo copy, re-run the `install` above. The `nopass` grant is
limited to the read-only `smbstatus` binary; confirm it works without a prompt
with `doas -n /usr/bin/smbstatus --json`.

---

The stowed packages differ: edits to a file's _contents_ take effect
immediately (symlinks) — just `daemon-reload` / `reload smb` as appropriate. The
Samba password for `david` lives in the tdbsam passdb, not in this repo
(`doas smbpasswd -a david`).
