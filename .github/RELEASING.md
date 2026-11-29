# Releasing Threedx

Threedx is released on GitHub only, as [GitHub Releases](https://github.com/timradtke/threedx/releases). It is **not** published on PyPI. Users install a release from its git tag (`git+https://github.com/timradtke/threedx@v0.2.0`) or from the wheel attached to the release (see `docs/howto/install.md`).

## Versioning

Versions follow [semantic versioning](https://semver.org): `MAJOR.MINOR.PATCH`. Before 1.0, a minor release (0.2 → 0.3) may change behavior or the API, and a patch release (0.2.0 → 0.2.1) only fixes bugs. A pre-release has a suffix such as `0.3.0rc1`, `0.3.0b1`, or `0.3.0a1`.

Each release is a tag `vX.Y.Z` on the `main` branch. Tags are never moved or reused once pushed.

## Making a release

1. On a branch, prepare the release:
   - Set `version` in `pyproject.toml` (or run `uv version X.Y.Z`) and `release` in `docs/conf.py`, then run `uv lock`.
   - In `NEWS.md`, give the release its own `## threedx X.Y.Z` section, describing the changes since the previous release. This section becomes the release notes.
2. Merge the branch into `main` and wait until CI is green.
3. Tag the merge commit and push the tag:

   ```bash
   git checkout main
   git pull
   git tag -a vX.Y.Z -m "threedx X.Y.Z"
   git push origin vX.Y.Z
   ```

4. Pushing the tag starts the `release` workflow (`.github/workflows/release.yml`). It:
   1. checks that the tag matches the version in `pyproject.toml`, that `NEWS.md` has a section for the version, and that the tagged commit is on `main`;
   2. runs the full test matrix (`pytest.yml`) on the tagged commit;
   3. builds the sdist and wheel with `uv build`;
   4. creates the GitHub Release "threedx X.Y.Z", with the `NEWS.md` section as notes and both files attached. Tags with a pre-release suffix are marked as pre-releases.
5. Check the release on the [releases page](https://github.com/timradtke/threedx/releases), and that it installs:

   ```bash
   uv run --isolated --no-project --with "git+https://github.com/timradtke/threedx@vX.Y.Z" \
       python -c "import threedx; print(threedx.__version__)"
   ```

## If the release workflow fails

- **A check fails** (for example, the tag does not match `pyproject.toml`): delete the tag locally and on GitHub (`git tag -d vX.Y.Z` and `git push origin :refs/tags/vX.Y.Z`), fix the problem on `main`, and tag again. This is the only situation in which a tag may be deleted, since nothing was released.
- **Tests fail, or a temporary error occurs**: after the cause is fixed (or for a temporary error), re-run the failed jobs from the Actions tab. Alternatively, run the `release` workflow manually ("Run workflow", with the tag as input). If a release was half-created, delete it on GitHub first. If the tagged code itself needs a fix, release a new patch version instead of moving the tag.

## Not publishing to PyPI

`pyproject.toml` contains the classifier `Private :: Do Not Upload`. PyPI rejects any upload of a package with a `Private ::` classifier, so an accidental `uv publish` or `twine upload` fails. To publish on PyPI in the future, remove the classifier and add a publishing step (for example, trusted publishing) to the release workflow.

## Recommended GitHub settings

- **Tag ruleset** (Settings → Rules → Rulesets): target tags matching `v*`, and restrict deletions and updates (non-fast-forward). This keeps released tags from being moved.
- **Immutable releases** (Settings → General, if available for the repository): prevents changing a release's files after it is published.

## The first releases

- **v0.1.0** was never tagged. To make it installable, tag commit `e162dc6` (the last commit before 0.2.0) and create its release by hand, because that commit predates `NEWS.md` and this workflow:

  ```bash
  git tag -a v0.1.0 e162dc6 -m "threedx 0.1.0"
  git push origin v0.1.0
  ```

  The push starts the release workflow, which fails at its first check because neither the release script nor `NEWS.md` exists at that commit; that is expected. Then create the release in the GitHub UI (Releases → "Draft a new release", tag `v0.1.0`, notes "Initial version."). Optionally attach a wheel built from the tag with `git worktree add /tmp/threedx-0.1.0 v0.1.0 && cd /tmp/threedx-0.1.0 && uv build`.
- **v0.2.0** is the first release made by the workflow: merge the 0.2.0 changes into `main`, then tag and push `v0.2.0` as described above.
