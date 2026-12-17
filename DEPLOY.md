# Deploying Corpus-DB v2 to a Fresh Vultr Server (Under $10/mo, Zero Secrets in Git)

This guide walks through deploying Corpus-DB v2 to a fresh NixOS VPS on Vultr with attached Block Storage for the ~86 GB corpus snapshot, automatic HTTPS via Caddy, Anubis + CrowdSec scraper protection, and **zero secrets stored in Git**.

---

## 1. Recommended Vultr Sizing (Under $10/mo)

| Resource | Vultr Plan | Specs | Monthly Cost |
|---|---|---|---:|
| **VPS** | Cloud Compute — Regular Performance *(or High Frequency NVMe)* | 1 vCPU, 1 GB RAM, 25–32 GB SSD | **$5.00** *(or $6.00)* |
| **Snapshot Storage** | Block Storage — Standard ($18/TB/mo = $0.018/GB) | **150 GB** *(or **200 GB** for blue/green swaps)* | **$2.70** *(or $3.60)* |
| **Total** | | | **$7.70 – $9.60 / mo** |

### Steps in the Vultr Console
1. **Deploy New Instance:**
   - Choose **Cloud Compute** → **Regular Performance** ($5/mo, 1 vCPU / 1 GB RAM) or **High Frequency** ($6/mo).
   - Pick a region near you (e.g. New Jersey or Seattle).
   - Pick **Ubuntu 24.04** or **Debian 12** as a temporary bootstrap OS (we will replace it cleanly with NixOS using `nixos-anywhere`), and select your SSH key.
2. **Create & Attach Block Storage:**
   - Go to **Products → Storage → Block Storage → Add Block Storage**.
   - Choose **Standard**, same region as your VPS, size **150 GB** (or **200 GB** for zero-downtime dual-snapshot upgrades).
   - Attach it to your new VPS instance (it appears as `/dev/vdb` or `/dev/disk/by-id/virtio-...`).
3. **Note your VPS IPv4/IPv6 addresses** (e.g., `203.0.113.42`).

---

## 2. Install NixOS via `nixos-anywhere`

From your local laptop inside the `corpus-db` repo (on branch `v2`):

1. **Double-check SSH keys in [nix/host.nix](nix/host.nix)** (`users.users.jon.openssh.authorizedKeys.keys`). Prefer an `ed25519` SSH key (`ssh-keygen -t ed25519`).
2. **Run `nixos-anywhere`** to wipe the temporary OS, partition the root disk with [nix/disko.nix](nix/disko.nix), and install NixOS with `corpus-server`, Caddy, Anubis, and CrowdSec:
   ```bash
   nix run github:nix-community/nixos-anywhere -- \
     --flake .#corpus-db \
     root@<VULTR_IP>
   ```
3. After reboot (~2–3 minutes), verify you can SSH in as `jon`:
   ```bash
   ssh jon@<VULTR_IP>
   ```
   *(OpenSSH 9.9+/10.0+ negotiates post-quantum hybrid key exchange `mlkem768x25519-sha256` / `sntrup761x25519-sha512` automatically! Verify with `ssh -v jon@<VULTR_IP> 2>&1 | grep kex:`.)*

---

## 3. Format & Mount the Vultr Block Storage Volume

SSH into the VPS and format the attached Block Storage volume (`/dev/vdb`) once, then mount it at `/var/lib/corpus-db`:

```bash
# 1. Confirm the block storage device name (look for your 150G/200G disk, typically /dev/vdb)
lsblk

# 2. Format as ext4 with a clean label (ONLY on the fresh, empty block volume!)
sudo mkfs.ext4 -L corpus-data /dev/vdb

# 3. Mount immediately and create the v2 directory layout
sudo mkdir -p /var/lib/corpus-db
sudo mount /dev/disk/by-label/corpus-data /var/lib/corpus-db
sudo mkdir -p /var/lib/corpus-db/releases /var/lib/corpus-db/state
sudo chown jon:users /var/lib/corpus-db/releases
sudo chmod 0755 /var/lib/corpus-db /var/lib/corpus-db/releases
```

To make the mount persist across reboots, add this block to [nix/host.nix](nix/host.nix) and deploy:
```nix
fileSystems."/var/lib/corpus-db" = {
  device = "/dev/disk/by-label/corpus-data";
  fsType = "ext4";
  options = [ "noatime" "nofail" ];
};

# Optional 2 GB swapfile on root SSD for extra headroom on a 1 GB RAM VPS
swapDevices = [ { device = "/var/lib/swapfile"; size = 2048; } ];
```

---

## 4. Provision Secrets Out-of-Band (Zero Secrets in Git)

Because **no secrets or encrypted `.age` files are committed to Git**, there is zero "harvest now, decrypt later" exposure in your Git history.

### 4a. Generate Secrets Locally (Keep Your Own Encrypted Backup)
On your laptop, generate a 32-byte cookie secret and assemble a local temporary env file (never inside the Git repo—use e.g. `~/Private/corpus-db-secrets/server.env` with `chmod 0600`, backed up in your password manager or encrypted offline with `age` 1.3+ PQ hybrid keys):

```bash
mkdir -p ~/Private/corpus-db-secrets
chmod 0700 ~/Private/corpus-db-secrets

COOKIE_SECRET=$(openssl rand -hex 32)
cat > ~/Private/corpus-db-secrets/server.env <<EOF
CORPUS_COOKIE_SECRET=${COOKIE_SECRET}
# Fill in once you create OAuth apps at https://github.com/settings/developers and https://orcid.org/developer-tools
# GITHUB_CLIENT_ID=...
# GITHUB_CLIENT_SECRET=...
# ORCID_CLIENT_ID=...
# ORCID_CLIENT_SECRET=...
EOF
chmod 0600 ~/Private/corpus-db-secrets/server.env
```

> **Setting up OAuth Callback URLs:**
> - **GitHub OAuth App:** Callback URL = `https://corpus-db.org/auth/github/callback`
> - **ORCID OAuth App:** Redirect URI = `https://corpus-db.org/auth/orcid/callback`

### 4b. Copy Secrets Directly to the Server Over Post-Quantum SSH
```bash
# Copy over PQ-negotiated SSH directly into root-only /etc/corpus-db/secrets/server.env
ssh jon@<VULTR_IP> 'sudo install -d -m 0700 -o root -g root /etc/corpus-db/secrets'
cat ~/Private/corpus-db-secrets/server.env \
  | ssh jon@<VULTR_IP> 'sudo tee /etc/corpus-db/secrets/server.env >/dev/null && sudo chmod 0600 /etc/corpus-db/secrets/server.env'
```

`corpus-db.service` reads `/etc/corpus-db/secrets/server.env` via systemd `EnvironmentFile=-/etc/corpus-db/secrets/server.env` as root before dropping privileges to its isolated `DynamicUser`.

---

## 5. Upload the Immutable Snapshot & Activate

Push your locally built snapshot (`corpora/releases/2026-12-12-pg-v3/`) to the server with resumable `rsync` (no need to re-mirror Project Gutenberg on the VPS!):

```bash
rsync -aH --info=progress2 --partial \
  corpora/releases/2026-12-12-pg-v3/ \
  jon@<VULTR_IP>:/var/lib/corpus-db/releases/2026-12-12-pg-v3/
```

Once the transfer completes, flip the atomic `current` symlink and start/reload `corpus-db`:

```bash
ssh jon@<VULTR_IP> '
  ln -sfn /var/lib/corpus-db/releases/2026-12-12-pg-v3 /var/lib/corpus-db/releases/current &&
  sudo systemctl restart corpus-db
'
```

For future snapshots (`pg-v4`, etc.), upload the new directory alongside the old one, flip `current`, and run `sudo systemctl reload corpus-db` (`SIGHUP`) for **zero-downtime atomic hot-swap**!

---

## 6. Point DNS & Verify Production

1. In your DNS provider, point `corpus-db.org` (`A` and `AAAA` records) to your Vultr VPS IP.
2. Caddy automatically obtains and renews a Let's Encrypt TLS certificate on the first HTTPS request.
3. Verify from your laptop:
   ```bash
   curl -s https://corpus-db.org/api/v1/health | jq .
   curl -s "https://corpus-db.org/api/v1/search?q=universally&limit=3" | jq '.[0] | {title, work_id}'
   ```

---

## 7. Future Code / NixOS Updates

Whenever you push updates to `corpus-server` or `nix/host.nix`, deploy safely with automatic rollback via `deploy-rs`:

```bash
nix run github:serokell/deploy-rs -- .#corpus-db
```

---

## 8. Co-Hosted Service: Macro-Etymological Analyzer (`macro-etym.org`)

This VPS also co-hosts **`https://macro-etym.org`** (`services.macroetym` on `127.0.0.1:8501`, behind the same Caddy auto-TLS + CrowdSec stack):

- Configured in [`flake.nix`](flake.nix) (`macro-etym` input + `macro-etym.nixosModules.default`) and [`nix/host.nix`](nix/host.nix) (`macroetymDomain = "macro-etym.org"`, `enableMacroetymPublicDomain = true`, `memoryMax = "1536M"` — raise to `"2500M"` after upgrading to 4 GB RAM).
- Data lives on the root SSD at `/var/lib/macroetym/` (`etymology.sqlite`, `texts/`, and `cache/`), writable by `jon:users` for `rsync` updates.
- See `~/Programaroj/macro-etym/DEPLOY.md` for precomputing and syncing `macro-etym` web caches, and `plans/spacy-linguistic-annotations.md` for the versioned SpaCy Parquet annotation pipeline (`tools/annotate_spacy.py`).
