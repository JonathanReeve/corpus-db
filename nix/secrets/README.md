# Corpus-DB v2 Secrets (`agenix`)

Encrypted `.age` files in this directory are safe to commit to Git and are decrypted at boot only into `/run/agenix/` (never stored in the world-readable `/nix/store`).

## Setup Steps

1. Add the target VPS's `/etc/ssh/ssh_host_ed25519_key.pub` to `nix/secrets/secrets.nix`.
2. Encrypt each secret with `agenix`:
   ```bash
   cd nix/secrets
   nix run github:ryantm/agenix -- -e cookie-secret.age
   nix run github:ryantm/agenix -- -e orcid-client-secret.age
   nix run github:ryantm/agenix -- -e github-client-secret.age
   ```
3. Set `services.corpus-db.orcidClientId` and `services.corpus-db.githubClientId` in `nix/host.nix` (client IDs are public).
