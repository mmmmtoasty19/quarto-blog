# Automate blog deploy with GitHub Actions

Saved from a Posit Assistant session so it can be resumed on another computer.
Original plan: `~/.posit/assistant/plans/2026-11-24-1348-plan.md` (local to the first machine).

## Findings
- Quarto website, `freeze: auto`, output to `_site` (gitignored), default branch `main`.
- `_freeze/` is tracked. Only R chunks; renv.lock present; no workflows existed before this.
- Julia: `Project.toml` exists but no Julia chunks are rendered.
- Local Quarto version: 1.9.38 (pinned in the workflow).

## Decisions
- Deploy: Action renders, then rsync over SSH to the VM.
- CI does not execute R; it relies on committed `_freeze`.
  Workflow: render locally -> commit `_freeze` -> push -> CI runs `quarto render` -> deploy.

## Status
- [x] 1. Local `quarto render` done; `_freeze` up to date and committed (git status clean).
- [ ] 2. Freeze-only render without R: untested, first CI run will confirm.
- [x] 3. `kyle_resume.pdf`, `kyle.jpg`, `styles.css` land in `_site`; no `resources:` needed.
- [ ] 4. VM setup (manual): deploy user with write access to web root; `ssh-keygen -t ed25519`; add public key to `authorized_keys`.
- [ ] 5. GitHub secrets (manual): `SSH_PRIVATE_KEY`, `SSH_HOST`, `SSH_USER`, `SSH_KNOWN_HOSTS` (`ssh-keyscan -H <host>`), `DEPLOY_PATH`.
- [x] 6. `.github/workflows/publish.yml` written (untested): push to `main` + `workflow_dispatch`
  (dry-run defaults to true for manual runs only), concurrency group, `contents: read`, rsync `--delete`.
  Caution: a push to `main` deploys for real with no dry run.
  Run the manual dry run first, or merge from a branch.
- [ ] 7. Test: manual dry run, then real run; confirm site on VM; stop committing `_site`.
- [ ] 8. Optional: README note on the workflow.

## Open items / risks
- Web root path unknown; VM must be reachable from GitHub-hosted runners
  (otherwise use a self-hosted runner).
- A stale freeze makes CI fail without R: render locally first.
