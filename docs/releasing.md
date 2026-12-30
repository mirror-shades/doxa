# Releasing Doxa

Use **Actions → Release → Run workflow** to rehearse a version on a branch.
The rehearsal runs CI and tests the archives on all five platforms. It leaves
the packages and checksums in the `doxa-release` Actions artifact for seven days.

To publish, push a new version tag on the intended commit, for example

```sh
git tag -a v0.5.0-alpha.1 -m "Doxa 0.5.0-alpha.1"
git push origin v0.5.0-alpha.1
```

Use `vMAJOR.MINOR.PATCH` with an optional SemVer prerelease suffix and no
build metadata. The tag supplies the version printed by `doxa --version`.
Leave `build.zig.zon` at `0.0.0-dev` for unversioned builds. Once CI and all
five archive tests pass, the workflow publishes the tested files and
`SHA256SUMS` with generated notes. Tags with a suffix such as `-alpha.1`
create GitHub prereleases.

Every release, prereleases included, then publishes the
[docs site](https://mirror-shades.github.io/doxa/) from the tagged commit, so the
site describes the latest release and not `master`.

To build the same packages locally, use an empty output directory and
Python 3.11 or newer for compression. This command writes archives under
`release-out/dist/` and makes no changes to GitHub.

```sh
zig build compress "-Dversion=0.5.0-alpha.1" "-Doutput-dir=release-out"
```
