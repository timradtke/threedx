# Install Threedx

Threedx supports Python 3.10 and newer, and depends only on numpy (1.22 or newer, including numpy 2). It can be installed alongside forecasting benchmarks such as [GIFT-eval](https://github.com/SalesforceAIResearch/gift-eval) and [fev-bench](https://github.com/autogluon/fev), and alongside [GluonTS](https://github.com/awslabs/gluonts).

Install Threedx from Github. Use either `pip`...

```bash
pip install "git+https://github.com/timradtke/threedx"
```

... or use [uv](https://docs.astral.sh/uv):

```bash
uv pip install "git+https://github.com/timradtke/threedx"
```

From within a [python project managed with uv](https://docs.astral.sh/uv/guides/projects/), you can add `threedx` (showing
SSH as an alternative to HTTPS authentication):

```bash
uv add git+ssh://git@github.com/timradtke/threedx
```

The following syntax lets you install Threedx along with optional dependencies (e.g. `matplotlib` for graphics):

```bash
uv add "threedx[graphics] @ git+ssh://git@github.com/timradtke/threedx"
```

The same works when using pip.

## Install a specific version

The commands above install the latest development version from the `main` branch. Each release of Threedx is a tag of the form `vX.Y.Z` on GitHub; see the [list of releases](https://github.com/timradtke/threedx/releases) for all versions and what changed in each. Append `@<tag>` to the repository URL to install a specific version:

```bash
pip install "git+https://github.com/timradtke/threedx@v0.2.0"
uv pip install "git+https://github.com/timradtke/threedx@v0.2.0"
```

In a project managed with uv, `--tag` records the version in `pyproject.toml` (and the exact commit in `uv.lock`):

```bash
uv add "git+https://github.com/timradtke/threedx" --tag v0.2.0
```

With optional dependencies:

```bash
pip install "threedx[graphics] @ git+https://github.com/timradtke/threedx@v0.2.0"
```

To declare the dependency in a `requirements.txt` file or in the `dependencies` of a `pyproject.toml`, use the same form:

```text
threedx @ git+https://github.com/timradtke/threedx@v0.2.0
```

Each release also provides a built wheel. Installing it requires neither git nor a build step, which helps behind proxies, offline (download it once), or in Docker images:

```bash
pip install "https://github.com/timradtke/threedx/releases/download/v0.2.0/threedx-0.2.0-py3-none-any.whl"
```

Threedx is not published on PyPI.
