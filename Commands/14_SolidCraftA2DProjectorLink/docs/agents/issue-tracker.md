# Issue tracker: Local Markdown

Issues and specs for this project live as markdown files in `.scratch/` (gitignored).

## Conventions

- One feature per directory: `.scratch/<feature-slug>/`
- The spec is `.scratch/<feature-slug>/spec.md`
- Implementation issues are one file per ticket at `.scratch/<feature-slug>/issues/<NN>-<slug>.md`, numbered from `01`
- Triage state is recorded as a `Status:` line near the top of each issue file (see `triage-labels.md`)
- Comments append to the bottom of the file under a `## Comments` heading

## When a skill says "publish to the issue tracker"

Create a new file under `.scratch/<feature-slug>/` (creating the directory if needed).

## When a skill says "fetch the relevant ticket"

Read the file at the referenced path.

## Wayfinding operations

Used by `/wayfinder`. The **map** is a file with one **child** file per ticket.

- **Map**: `.scratch/<effort>/map.md` (Notes / Decisions-so-far / Fog).
- **Child ticket**: `.scratch/<effort>/issues/NN-<slug>.md`, numbered from `01`, with `Type:` (`research`/`prototype`/`grilling`/`task`) and `Status:` (`claimed`/`resolved`).
- **Blocking**: `Blocked by: NN, NN` near the top; unblocked when every listed file is `resolved`.
- **Frontier**: scan `.scratch/<effort>/issues/` for open, unblocked, unclaimed files; lowest number wins.
- **Claim**: set `Status: claimed` and save before working.
- **Resolve**: append the answer under `## Answer`, set `Status: resolved`, and append a context pointer (gist + link) to `map.md`.
