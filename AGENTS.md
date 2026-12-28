# AGENTS.md

Instructions for AI coding agents

## Safety Rules (Non-Negotiable)

- **Secrets, local config & databases:** Never read, print, edit, or commit `.env`, `.env.*`, `secrets_/`, `*.key`, `*.pem`, `*credentials*`, `token.json`.
- **Live external services & databases:** Never run scripts, commands, or queries against live Google Drive, Google Sheets, or MotherDuck without explicit user permission.
- **Public CI & workflow security:** Scope GitHub Actions secrets strictly per-step via `env:`, never expose secrets on `pull_request` triggers, and never log tokens, credentials, spreadsheet IDs, or submitter emails.
- **Virtual environments & packages:**
  - Always run Python/R/etc. inside a project virtual environment (`.venv` for Python, `renv` for R); never use system runtimes.
  - Ask before installing new packages or updating dependency files (`requirements.txt`, `package.json`, or lockfiles such as `package-lock.json`).
  - Only install packages inside the project's virtual environment (`.venv` for Python, `renv` for R)—never system-wide or outside the project.

## Sessions
- Run shell commands one per `run_command` call during session start and end (do not chain commands with `;`).
- **Start** (before reading or editing code):
  - Check `git status --short --branch` and confirm you are not on `main`.
  - Run `git pull --ff-only` if the working tree is clean.
  - If on `main`, the working tree is dirty, or `git pull --ff-only` fails, stop and ask the user before proceeding.
  - Verify virtual environment/dependencies if running code (`.venv` for Python, `renv` for R; create if missing).
  - Read `HANDOFF.md` (and any referenced `DECISIONS.md` entries) for context, and briefly show any carried-forward items (**Untested / Unverified**, **Active Assumptions / Open Questions / Blockers**, and **Next Steps**) in chat.
- **End:**
  - Remove temporary files and check `git status --short --branch` (confirm work is committed or intentionally uncommitted).
  - Use `session-handoff` to update `HANDOFF.md` directly and `decision-log` to append any new decisions to `DECISIONS.md` (drafting `DECISIONS.md` entries in chat for approval unless explicitly asked to save).

## Git & Commits

- Always get user confirmation before running `git commit` or `git push`.
- Developing and committing on `main` is not allowed.
- Use Conventional Commits (`feat:`, `fix:`, `docs:`, `chore:`, `refactor:`, `test:`, `ci:`).
- **Pre-Commit Audit** (before `git commit`):
  - Run relevant tests (when code/tests changed).
  - Run `write-docs` (pre-commit review) and `code-audit` on modified files, and check if `DECISIONS.md` needs an update (update `HANDOFF.md` at session end only).
  - Propose a commit message and wait for user confirmation before applying edits or committing.
