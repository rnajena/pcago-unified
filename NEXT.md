# NEXT.md — current working state

_Last updated: 2026-12-07 (end of session)_

# Current Status

- Repo **`rnajena/pcago-unified`**. **PR #10 merged** into `master` (merge commit `53ef896`, 2026-12-07);
  `master` = content of the published image. Feature branch `issue-10-modernize-docker` kept (not deleted).
- Issue **#9** was auto-closed by the merge and **reopened on purpose**: stays open until KSZ has deployed
  `2.0.1` and it ran 1–2 weeks without the previously reported crashes.
- **Released image: `trichterhub/pcago-server:2.0.1` = `:latest`** on Docker Hub,
  digest `sha256:6fa2106c5ec2c8ea5e7fa2b48c5d27c2288372a331dcf9bb2098bf4b801d3a1c`,
  built from `71fb9f7` (`PCAGO_VERSION=2.0.1-71fb9f7`).
  - `rocker/shiny:4.6.2` pinned by digest → Ubuntu 26.04.1 LTS, R 4.6.2, Shiny Server 1.5.25 (bundled Node.js 24)
  - **Two-stage build**: runtime stage runs `apt-get upgrade`, keeps only runtime libs (`docker/runtime-deps.sh`),
    purges compilers + all `-dev` packages; build fails on unresolved `.so` or non-loading R package (191 load).
  - R packages from `src/renv.lock` (163 direct pkgs, Bioconductor 3.23, CRAN snapshot P3M 2026-11-22)
  - non-root `shiny` (uid 999), HEALTHCHECK, server log → `docker logs`, app logs → `/home/shiny/logs`,
    `docker/shiny-server.conf` (port 8000, websockets disabled for Apache)
  - Tests on the release image: smoke test 16/16, browser test PASS, healthy, clean log. Size unchanged: ≈1.15 GB compressed (`2.0`: 1.17 GB) —
    the purge hides the toolchain but it stays in the rocker base layers. Earlier "4.36 → 1.15 GB" was wrong
    (compared Docker Desktop's unpacked size with the compressed size; corrected 2026-12-07).
  - **Trivy 0.77.0** on the pushed `2.0.1`: 621 findings, **0 CRITICAL, 0 HIGH**, 601 MEDIUM (mostly ffmpeg),
    20 LOW. Only 1 fixable: CVE-2026-97054 (MEDIUM, Go stdlib) in `/usr/bin/pebble` (Ubuntu base, not
    dpkg-managed, never run). `2.0` had 3766 (31 CRITICAL / 401 HIGH, all in `linux-libc-dev`).
  - Report for KSZ: `~/Downloads/trivy-pcago-server-2.0.1.json` (+ `.txt`) on Martin's Mac.
- `trichterhub/pcago-server:2.0` (single-stage, `ac96d9f`) is also on Docker Hub; superseded by `2.0.1`.
- Dependabot: 51 open alerts were all `electron` in `src-electron/package.json` (removed by PR #10) →
  should auto-close after GitHub rescans `master`.
- Local container `pcago-test` (port 8000) runs `2.0.1`.

# Current Focus

**KSZ deployment of `2.0.1`.** The KSZ email was drafted in the session (see session note 2026-12-07);
Martin sends it himself, with the corrected Trivy paragraph and the `2.0.1` JSON report attached.

# Next Tasks

1. [ ] Martin sends the KSZ note (tag `2.0.1`/digest, Trivy report). Wait for KSZ's deployment slot / feedback.
2. [ ] After deployment: watch for the previously reported crashes for 1–2 weeks (`docker logs`, app logs),
       then close issue #9.
3. [ ] Check that the 51 Dependabot alerts closed; otherwise dismiss them as "no longer used".
4. [ ] Manual test of paths not covered by automated tests: own file uploads, downloads, PCA movie export
       (.mp4 — ffmpeg is present, the smoke test only checks the binary), BioMart + AnnotationHub import
       (external APIs), GO browser.
5. [ ] Regenerate `src/legal/licenses.md` for the new package versions (still lists 2018 packrat versions).
6. [ ] Check the sample annotation importer with source "Example data": fails with "No data to be imported
       selected!" (parameter checkboxes not offered for sample source). Probably pre-existing; the
       "Load example data" link works.
7. [ ] Optional, next release: `rm /usr/bin/pebble` in `Dockerfile_server` (last fixable Trivy finding).
7a. [ ] Optional: really smaller image — final stage from plain Ubuntu 26.04 with R + Shiny Server copied in
       (not rocker/shiny). Larger change, more risk; only if size matters to KSZ.
8. [ ] Optional: GitHub Actions to build the image + run smoke/browser tests (+ Trivy) on native amd64.
9. [ ] Optional: delete branch `issue-10-modernize-docker` (merged) if Martin agrees.

# Open Questions

- Does KSZ want anything beyond the JSON Trivy report (other formats, SBOM)?
- KSZ's current `docker run` setup (log volume, restart policy) — the email example assumes a volume at
  `/home/shiny/logs`.

# Known Issues / Risks

- External BioMart / AnnotationHub APIs may have changed since 2018 — untested in the new stack.
- Further R 4.x behaviour changes may surface in UI paths not covered by the browser test
  (pattern to look for in logs: `Warning: Error in ...`; see CLAUDE.md → S4 generics).
- R packages cannot be installed in the final image (no compilers) — new system deps go into the builder stage.
- Builds on Apple Silicon run under emulation (~15 min uncached, needs the `renv.tar.exe = ""` workaround).
- Help pages log "File ... not found (hence cannot be embedded)" warnings with markdown ≥ 2 (harmless).

# Recent Decisions

- 2026-11-23: Work in `rnajena/pcago-unified`; old repo superseded; issue recreated as pcago-unified#9.
- 2026-11-23: Base `rocker/shiny:4.6.2` (Ubuntu 26.04 LTS) pinned by digest; renv replaces packrat; no separate Node.js.
- 2026-11-23: Legacy 18.04/packrat tooling and the Electron desktop app removed (Docker is the local option).
- 2026-11-23: S4/validation disconnect fixed centrally in `src/global.R`.
- 2026-12-07: Martin's Docker Hub account has push rights to `trichterhub`; `2.0` pushed.
- 2026-12-07: Two-stage Dockerfile + `apt-get upgrade`; released as **`2.0.1`**; KSZ deploys `2.0.1`.
- 2026-12-07: `pebble` finding accepted for now (MEDIUM, unused binary) instead of a `2.0.2` release.
- 2026-12-07: PR #10 merged with a merge commit (not squash) so the image's commit `71fb9f7` stays in `master`.
- 2026-12-07: Martin sends the KSZ email; if it already contained "4.36 GB → 1.15 GB", a one-line correction
  (size essentially unchanged) is needed.
- 2026-12-07: Issue #9 stays open until the deployment has run 1–2 weeks without crashes.
