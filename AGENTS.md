<!--
  Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.

  $COPYRIGHT$

  Additional copyrights may follow

  $HEADER$
-->

# AGENTS.md

Guidance for AI coding agents (and the humans driving them) working in
the Open MPI source tree. This file is an *orientation map*, not the
full rulebook: the authoritative, human-maintained documentation lives
under [`docs/developers/`](docs/developers/) and
[`docs/contributing.rst`](docs/contributing.rst) (rendered at
<https://docs.open-mpi.org/>). When this file and those docs disagree,
**the docs win** — and please fix this file.

AI-assisted contributions are welcome. But Open MPI runs on the largest
supercomputers in the world and across a huge range of operating
systems and hardware. We want careful, portable, performant code — not
plausible-looking code that solves one problem in one environment at the
expense of others. Hold yourself to the same bar as a thoughtful human
contributor.

## What Open MPI is

Open MPI is an open source implementation of the [Message Passing
Interface (MPI) specification](https://www.mpi-forum.org/docs/) — a
high-level library for sending discrete, typed messages between
processes, independent of the underlying network or OS. It also
includes a run-time system that launches and manages the lifecycle of
many processes across many hosts as a single MPI "job".

## The mental model: three projects

The code base is divided into three *projects*, which are strict
abstraction barriers — each compiles to its own library with a one-way
dependency order:

```
OSHMEM  (liboshmem)   OpenSHMEM API layer
   │  depends on
OMPI    (libmpi)      MPI API layer + language bindings
   │  depends on
OPAL    (libopen-pal) portability layer (OS/arch abstractions)
```

- **OPAL** — portability primitives. Symbols prefixed `opal_` / `OPAL_`.
  This is where most OS/arch `#if` blocks belong.
- **OMPI** — everything the MPI standard mandates: the language bindings
  (C and several Fortran flavors) on top, MCA frameworks
  underneath. Symbols prefixed `ompi_` / `OMPI_`; only *official* MPI
  symbols get `MPI_` / `mpi_`.
- **OSHMEM** — the OpenSHMEM API layer; sibling to OMPI, changes slowly.
  Symbols prefixed `oshmem_` / `OSHMEM_`.

**Linker boundary (a real, hard error if you violate it):** code in a
lower layer *cannot* directly call functions in a higher layer. OPAL
cannot call OMPI or OSHMEM; OMPI cannot call OSHMEM. The legal way for a
lower layer to reach upward is a **callback function pointer** handed
down from the higher layer. Direct upward calls fail to resolve at link
time.

## MCA: the Modular Component Architecture

OPAL, OMPI, and OSHMEM are built almost entirely out of MCA plugins.
Read [`docs/developers/terminology.rst`](docs/developers/terminology.rst)
and the MCA section it points to before doing real work. The hierarchy:

- **Project** → **Framework** → **Component** → **Module** (runtime
  instance, like a C++ object). Each level is isolated from its
  siblings; a framework exposes a top-level header for its public API.
- Example: `opal/mca/btl/` is the BTL framework in OPAL;
  `opal/mca/btl/tcp/` is one component within it.
- **MCA parameters** let users change behavior at run time (env var,
  file, CLI). **Prefer adding an MCA parameter over hard-coding a
  constant** — this is idiomatic and expected here.

## Golden rules (the things agents most often get wrong)

From [`docs/developers/source-code.rst`](docs/developers/source-code.rst)
and [`docs/contributing.rst`](docs/contributing.rst):

- **Prefix rule.** Filenames are prefixed `<framework>_<component>`.
  Public symbols in a component are prefixed
  `<project>_<framework>_<component>` (`<project>` ∈ `mca`, `opal`,
  `ompi`, `oshmem`). Non-public symbols must be `static` or otherwise
  kept out of global scope. When in doubt, add the prefix.
- **Include `<level>_config.h` first** — `opal_config.h`,
  `ompi_config.h`, or `oshmem_config.h` for the layer you're in — as the
  very first `#include`, before any system header.
- **Use the `__opal_attribute_*__` macros for compiler attributes.**
  [`opal/include/opal_config_bottom.h`](opal/include/opal_config_bottom.h),
  pulled in transitively by `opal_config.h`, defines portable wrappers —
  `__opal_attribute_unused__`, `__opal_attribute_noreturn__`,
  `__opal_attribute_format__`, `__opal_attribute_deprecated__`, and many
  more — that expand to the appropriate `__attribute__((...))` on
  compilers that support it and to nothing elsewhere. Reach for these
  (for example, to mark an unused function parameter) rather than writing
  a bare `__attribute__` or leaving a warning unaddressed.
- **MPI back-end code must never call public `MPI_*()` APIs.** The
  bindings are thin wrappers; call the internal `ompi_*` routines, not
  the user-facing entry points.
- **Be very careful with `OMPI_HIDDEN` (and `OPAL_HIDDEN` /
  `OSHMEM_HIDDEN`).** These mark a symbol as *not* exported from the
  shared library that defines it. As of Open MPI v6.0 the MPI interface
  is split across `libmpi` (Open MPI ABI) and `libmpi_abi` (standard MPI
  ABI), both linked against the internal `libopen_mpi`. If you hide an
  `ompi_*` symbol that is defined in `libopen_mpi` but *used* from the
  bindings compiled into `libmpi` and `libmpi_abi` (e.g., predefined
  handle objects like `ompi_mpi_comm_parent`, or helpers like
  `ompi_comm_split_type_hw_guided_support`), those two library links
  fail with unresolved symbols. Rule of thumb: if a symbol crosses a
  library boundary, use `OMPI_DECLSPEC` (or leave it un-annotated) —
  never `OMPI_HIDDEN`. Only hide symbols you are certain are private to a
  single DSO. See the "Symbol Visibility" section of
  [`docs/developers/source-code.rst`](docs/developers/source-code.rst)
  and [`ompi/mpi/README_ABI.md`](ompi/mpi/README_ABI.md).

  > **When hiding internal implementation functions with public ABI wrappers:**
  > If an internal function (e.g., `ompi_abi_*`) has a corresponding public ABI
  > function (e.g., `MPI_Abi_*`) and is only called through that wrapper, the
  > internal function can be marked `OMPI_HIDDEN`. Update any direct callers
  > (e.g., tests) to use the public wrapper. Note: Public wrappers may have
  > additional requirements (e.g., MPI initialization or error handling) not
  > present in the internal implementation.

- **New files need the standard copyright/license header.** Copy the
  multi-institution BSD header block — including the `$COPYRIGHT$` and
  `$HEADER$` tokens — from a neighboring file. If you substantially
  change an existing file, add your copyright line to its block.
- **`#define` logical macros to `0` or `1`; never `#undef` them.** Test
  with `#if FOO`, not `#ifdef FOO`, so a misspelling is a compiler
  error, not a silent false.
- **Put constants on the left** of equality tests: `if (NULL == ptr)`.
- **Always brace blocks**, even one-liners. **4-space indents, never a
  literal tab character**, in any language.
- C11 is required (Open MPI ≥ 6.0): C++-style `//` comments and C99
  mixed declarations are allowed and preferred. Fortran has no formal
  style — match the surrounding code.
- **Stay compiler-warning-free.** Open MPI strives to build with zero
  compiler warnings. Do not introduce code that adds new warnings.
- **Ignore new build products; never commit them.** If your change makes
  the build emit something new — a test binary, a generated source or
  header, a wrapper data file — add it to the top-level
  [`.gitignore`](.gitignore), in the block for its directory, matching
  the surrounding path style (repo-root-relative, no leading slash).
  Open MPI keeps essentially all ignores in that one file; per-directory
  `.gitignore` files are a rare exception, so don't create one. After a
  clean build, `git status` must be clean — an untracked generated file
  means you missed an entry, and committing the artifact itself is never
  the fix.

## Generated code: edit the source, not the output

The MPI C/Fortran bindings are **generated at build time** by the Python
generator under [`ompi/mpi/bindings/`](ompi/mpi/bindings/)
(`bindings.py` + `ompi_bindings/`), driven in part by official MPI
symbol/signature data pulled from the MPI Forum's `pympistandard`. If
you need to change a binding's behavior, change the **generator,
templates, or the back-end implementation** — never the emitted `.c`/`.h`
files.

Before adding or changing a binding template, read
[`docs/developers/bindings.rst`](docs/developers/bindings.rst). In
particular, the C code of a `use mpi_f08` template
(`ompi/mpi/fortran/use-mpi-f08/*.c.in`) never sees a Fortran `LOGICAL`:
the generated Fortran converts `LOGICAL` arguments to integers first, so
do not apply the `mpif.h` `OMPI_LOGICAL_2_INT()`-style macros there.

When you edit the generator itself (any file under
`ompi/mpi/bindings/`), the generated bindings will automatically be
regenerated on the next `make`. You do not need to manually delete or
regenerate them. However, you must ensure your generator changes are
correct before running `make`, as the build will incorporate your changes
immediately.

**Important:** If you add new files to or remove files from the generator
(e.g., adding a new Python module under `ompi/mpi/bindings/ompi_bindings/`),
you must update the `OMPI_BINDINGS_GENERATOR` variable in
[`Makefile.ompi-rules`](Makefile.ompi-rules) to include the new file(s) or
remove the deleted file(s). This ensures the build system properly tracks
dependencies. You must also add new files to `EXTRA_DIST` in
[`ompi/mpi/Makefile.am`](ompi/mpi/Makefile.am) so they are included in
distribution tarballs.

## Do NOT hand-edit

- **`3rd-party/` and the git submodules** (embedded OpenPMIx, and the
  Open MPI *fork* of PRRTE). Fixes belong upstream, not patched in here.
- **Autotools-generated output** — `configure`, `Makefile.in`,
  `config.status`, anything produced by `./autogen.pl`. Edit
  `configure.ac`, `Makefile.am`, or the m4 in [`config/`](config/)
  instead.
- **Generated MPI bindings** — see the section above.
- **Pre-rendered docs** — shipped HTML and generated man pages. Edit the
  RST sources under [`docs/`](docs/).

## Build and test

Open MPI uses the GNU Autotools (Autoconf / Automake / Libtool). From a
Git clone:

```sh
./autogen.pl            # regenerate the build system (one-time / after build-system changes)
./configure --prefix=/path/to/install
make -j                 # full builds are SLOW
make install
```

Out-of-tree (VPATH) builds are not required, but they are often helpful
for sanity checks because they avoid perturbing the source tree:

```sh
mkdir build && cd build
../configure --prefix=/path/to/install
make -j
```

See [`docs/developers/building-open-mpi.rst`](docs/developers/building-open-mpi.rst)
and the [install docs](docs/installing-open-mpi/) for options.

## Modifying the configure / build system

Editing the build system means regenerating it — `make` alone can't,
and trying will wedge the tree. If you change `configure.ac` or any
`config/*.m4` file (including the embedded oac/Autotools macros), the
change does not take effect until the build system is regenerated. Do
not rely on a plain `make`: Open MPI builds in maintainer mode, so
`make` auto-triggers a partial in-tree Autotools regeneration that
frequently fails (e.g., unexpanded `OAC_*` macros, `config.status`
errors) and can leave the tree half-regenerated and
unbuildable. Instead, regenerate and reconfigure explicitly:

```sh
./autogen.pl
./configure <same options as the original configure>
make -j
```

Recover the original configure invocation options from the existing
tree with `./config.status --config` (or read the header of
`config.log`). This process is slow but mandatory after any
build-system source change — there is no safe shortcut.

Note that editing `Makefile.am` files do *not* require the full
`autogen.pl` + `./configure` process.  A simple `make` will regenerate
the relevant `Makefile[.in]` files and then complete the build
successfully.

Note also that `Makefile.ompi-rules` is a special include file that
defines shared build rules and variables (like `OMPI_BINDINGS_GENERATOR`).
Changes to it also only require `make`, not the full `autogen.pl` +
`./configure` process.

## Python compatibility

Open MPI still supports Python 3.7 in some CI and user environments.
Python code in the build system, binding generators, documentation
tooling, and tests must remain compatible with Python 3.7 unless the
project-wide minimum is explicitly raised.  Do not use syntax or
standard-library APIs introduced after Python 3.7 without a fallback.
When changing Python parser logic, remember that some AST details differ
between Python 3.7 and newer versions.

**"Did I break it?" — layered:**

1. **Build cleanly.** A clean `make` after your change is the baseline.
   Open MPI is highly configurable at build time: many components,
   source files, directories, and generated artifacts are selected or
   omitted by `configure` and Automake based on the local environment.
   For any change to code or documentation that might be conditionally
   built, verify that your configured build is actually compiling or
   generating the thing you changed; do not assume this can be checked
   only by looking for `#if` blocks.
2. **Documentation-only changes can be narrower.** If the change is
   wholly under [`docs/`](docs/), it is often enough to configure with
   Sphinx support and run `make` in the `docs/` build directory instead
   of doing a full build, install, smoke test, or `make check`. Make
   sure Sphinx was really enabled by `configure`; one practical check is
   that `SPHINX_BUILD` in `config.status` names a valid executable.
3. **Quick smoke test.** After `make install`, put your `--prefix`'s
   `bin/` on your `PATH`, then build and run an example on the local
   host:

   ```sh
   cd examples && make        # compiles against the installed mpicc/mpifort wrappers
   mpirun --np 2 ./hello_c    # smallest launch + MPI_Init/Finalize sanity check
   mpirun --np 2 ./ring_c     # adds real point-to-point messaging
   ```
4. **Deeper validation** when your environment supports it: `make check`
   and the programs under [`test/`](test/). Be aware that the full suite
   and realistic MPI jobs frequently need a proper launcher and/or
   multiple hosts/specialized hardware — **do not assume you can run all
   of it locally, and don't report untested code as verified.**

**Test across environments when you can.** Portability across a wide
variety of environments is a core Open MPI goal. The primary development
environments are common Linux distributions and macOS, but the code is
expected to run far more widely. When container-based tooling is
available, it can be a practical way to reproduce, diagnose, and test
user-space behavior specific to an environment you aren't running
natively — for example, using Docker on macOS to exercise Linux
user-space code paths. (Containers don't replace real
network/hardware/launcher testing, but they're useful for OS and
user-space differences.)

**Add tests for new code.** Whenever practical, add unit tests under
[`test/`](test/) that are wired into `make check` (and therefore run in
CI). Prefer a `make check`-able test over a manual one-off so the
coverage sticks and regressions are caught automatically.

**Never bend a test to accommodate a bug.** Do not weaken, skip, or
rewrite an existing test — and do not craft a new one — merely to make
buggy behavior pass. Tests encode intended behavior: when one fails, the
default assumption is that the code is wrong, not the test. If you find a
genuine bug in the code base, identify it, report it, and where
appropriate fix it — don't paper over it in the test suite.

## Performance discipline

Performance is paramount: short-message **latency** and large-message
**bandwidth** are headline metrics, along with the ability to offload
work to networking/GPU hardware so the CPU can make progress
elsewhere. Microseconds — sometimes nanoseconds — matter, and much of
the hot path uses OS-bypass techniques talking directly to network,
CUDA, and ROCm hardware.

Concrete rules for hot paths:

- **Don't add allocations, locks, or branches to the critical
  send/receive path** without a clear, measured justification.
- **Guard debug output and expensive assertions behind
  `OPAL_ENABLE_DEBUG`** so release builds pay nothing for them.
- **Prefer an MCA parameter** to a hard-coded constant when a value
  might need tuning per environment.
- Keep environment-specific optimization where it belongs — generally in
  OPAL or in the hardware-specific component — not smeared across
  portable MPI logic.

## Working in a shared repository

Don't assume you're the only agent (or person) using this clone. In
particular, if you're working in a **git worktree**, other worktrees may
be active against the same underlying repository at the same time. Avoid
repo-wide git commands that reach outside your own working area and can
disrupt others — for example, `git worktree prune`, or `git stash`
(which writes to the repository-wide stash ref shared by all worktrees).
Keep your git operations scoped to your own branch and worktree.

As a narrow exception, creating a **new branch** when you need to park
work in progress (for example, instead of `git stash`) is fine. Just be
careful not to collide with branches that other agents or people may be
using in the same clone — pick a clearly-scoped, unlikely-to-clash name.

## Contributing

Authoritative process:
[`docs/contributing.rst`](docs/contributing.rst). Highlights agents must
honor:

- **Sign off every commit.** Each commit needs a `Signed-off-by:` line
  per the Contributor's Declaration — use `git commit -s`. Commits
  without it are not accepted. This applies to AI-assisted work too: the
  human submitter certifies the contribution.
- **Commit messages:** a short first line saying *what* changed, then a
  body explaining *why*. Open MPI does **not** use Conventional Commits
  (`feat:`/`fix:` prefixes) — write prose. Don't add AI tooling
  attribution. Wrap commit-message lines at around 75 characters.
- **Keep incidental fixes as their own commits.** Small "drive-by" bug
  fixes you notice while working on something else are welcome, but it is
  usually best to land them as standalone commits, separate from your
  main change, so each can be evaluated and reviewed on its own. One
  logical change per commit keeps history reviewable and easy to bisect.
- **Branch flow:** land on `main` first via a GitHub pull request, then
  cherry-pick to the relevant release branch(es) `vMAJOR.MINOR.x` with a
  `(cherry picked from commit ...)` line at the end of the commit
  message; use `git cherry-pick -x` to add it. Open MPI always lands
  commits on `main` and release branches through pull requests; never
  push directly to those branches. Never commit features directly to a
  release branch. See
  [`docs/developers/git-github.rst`](docs/developers/git-github.rst).
- **Update the docs and the changelog** when user-visible behavior
  changes: RST under [`docs/`](docs/), and a release-notes entry under
  [`docs/release-notes/changelog/`](docs/release-notes/changelog/)
  (`vMAJOR.MINOR.x.rst`).
- **In user-facing docs, the package's name is "Open MPI."** When
  referring to this software package as a whole in user-facing
  documentation, always write the formal name **Open MPI** — never the
  abbreviation "OMPI". ("OMPI" is correct only as the internal name of
  the middle project layer (OPAL → OMPI → OSHMEM) and its `ompi_` /
  `OMPI_` symbol prefix — never as a public-facing name for the
  package.)
- **Keep the LLM-friendly docs in sync.** The machine-readable MPI API
  artifacts (catalog, corpora, per-symbol pages, manifest) regenerate
  automatically from the man-page RST and binding metadata, so they
  cannot drift. The *curated* sources under
  [`docs/llms-src/`](docs/llms-src/) (the interface guide, examples,
  the `ompi_info` runtime-introspection guide, and the release-discovery
  guide) can: when a PR changes public MPI documentation, update the
  affected curated files when relevant.  The release-discovery guide
  mirrors the "Detecting new releases programmatically" section of
  [`docs/installing-open-mpi/downloading.rst`](docs/installing-open-mpi/downloading.rst);
  keep the two in sync. If you change the curated examples or the
  JSON Schemas, regenerate
  `specs/llms-friendly-docs/sample-records.jsonl` so `make check`
  (which validates the artifacts) still passes. See
  [`docs/developers/llm-friendly-docs.rst`](docs/developers/llm-friendly-docs.rst).

## Repository map

| Path | What's there |
|------|--------------|
| `opal/` | OPAL portability layer (`opal/mca/` = its frameworks) |
| `ompi/` | OMPI / MPI layer; `ompi/mpi/` = language bindings, `ompi/mca/` = frameworks |
| `ompi/mpi/README_ABI.md` | **MPI-5 ABI support** — how Open MPI supports the standardized binary interface |
| `oshmem/` | OpenSHMEM layer |
| `3rd-party/` | embedded upstreams + submodules (OpenPMIx, PRRTE fork) — don't hand-edit |
| `config/` | m4 macros for Autoconf / Automake / Libtool |
| `docs/` | all RST documentation (Sphinx); `docs/developers/` is the dev guide |
| `examples/` | small MPI example programs (good smoke tests) |
| `test/` | unit / functional tests |
| `contrib/` | unsupported contributed scripts and tools |

## Installed libraries and wrappers

Open MPI builds and installs multiple shared libraries with different purposes:

* **`libopen-pal`** — OPAL layer (portability primitives)
* **`libopen_mpi`** — Internal OMPI library containing implementation details;
  as of v6.0, this is an installed library (previously internal-only)
* **`libmpi`** — Standard Open MPI library providing the Open MPI ABI; links
  applications compiled with `mpicc`, `mpic++`, `mpifort` wrappers
* **`libmpi_abi`** — MPI standard ABI library (MPI-5.0 ABI version 1.0);
  links applications compiled with `mpicc_abi` wrapper; only installed when
  configured with `--enable-standard-abi` (the default)

**Linking behavior:**

* Standard `mpicc` wrapper links both `-lmpi` **and** `-lopen_mpi`. This
  ensures the dynamic linker finds all needed symbols, particularly on
  macOS where transitive dependencies must be explicit at link time.
* ABI wrapper `mpicc_abi` links **only** `-lmpi_abi`. The `libmpi_abi.so`
  library itself has `libopen_mpi` as a link-time dependency, so
  applications don't need to explicitly link it.
* `libmpi_usempi_ignore_tkr` is a **static archive on macOS** (`-static`
  in `config/ompi_setup_fc.m4`), and a static archive does not record the
  libraries it depends on. Code in that archive must not reference OPAL or
  internal OMPI symbols directly. Put such code in a shared library, such
  as `libmpi_mpifh`, which resolves its own dependencies at link time.

**pkg-config files:**

Open MPI installs pkg-config files in `$libdir/pkgconfig` as an alternative
to wrapper compilers:

* Standard MPI: `ompi.pc`, `ompi-c.pc`, `ompi-cxx.pc`, `ompi-fort.pc`
* MPI Forum ABI (when `--enable-standard-abi`): `ompi-forum-abi.pc`,
  `ompi-forum-abi-c.pc`, `ompi-forum-abi-cxx.pc`

## When in doubt

- Match the surrounding code's style and conventions — this is an old,
  multi-author code base with established patterns.
- Read the relevant [`docs/developers/`](docs/developers/) page before
  inventing a new pattern.
- Ask on the developer mailing list / a GitHub issue for anything large
  before writing it; see [`docs/contributing.rst`](docs/contributing.rst).
