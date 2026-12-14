# Releasing a new version

The package version is not set in any project file: `Ionide.KeepAChangelog.Tasks` reads it
from the highest `## [X.Y.Z] - YYYY-MM-DD` heading of `CHANGELOG.md`. While an
`## [Unreleased]` section is present, `Directory.Build.props` adds a `-dev` suffix (e.g.
`0.29.0-dev`). Release codenames are listed in `src/CSharpLanguageServer/ServerVersion.fs`
and shown by `--version` and on `initialize` (e.g. `0.29.0 (Merkinė)`).

The changelog parser is strict: release headings are exactly `## [X.Y.Z] - YYYY-MM-DD` (no
codename), entries sit under `### Added` / `### Changed` / `### Deprecated` / `### Removed` /
`### Fixed` / `### Security` (each at most once per release), and a release section holds
nothing but those subsections and their bullets. The build fails if `CHANGELOG.md` breaks
these rules.

1. In `CHANGELOG.md`, rename the `## [Unreleased]` heading to `## [X.Y.Z] - YYYY-MM-DD`. In
   `src/CSharpLanguageServer/ServerVersion.fs`, add `"X.Y.Z", "Codename"` at the top of the
   codename list (a Lithuanian place name not used by an earlier release).
2. Check the version the build will pick up:
   ```
   dotnet msbuild src/CSharpLanguageServer/CSharpLanguageServer.fsproj -t:SetVersionFromChangelog -getProperty:Version
   ```
3. Commit, tag (lightweight, bare version — no `v` prefix) and push:
   ```
   git commit -am "csharp-ls: X.Y.Z / Codename"
   git tag X.Y.Z
   git push origin main X.Y.Z
   ```
4. Run the `Build` workflow (`.github/workflows/build.yaml`, manual `workflow_dispatch` only —
   pushing a tag does not trigger anything) on `main` to produce the `.nupkg`, uploaded as the
   `packages` artifact:
   ```
   gh workflow run build.yaml --ref main
   ```
5. Create the GitHub release for tag `X.Y.Z`, titled `[X.Y.Z] - YYYY-MM-DD / Codename`, with the
   changelog section as its notes, ending with
   `**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/<previous>...X.Y.Z`.
6. Add a fresh `## [Unreleased]` heading (with a `### …` subsection) to `CHANGELOG.md` once new
   changes land.
