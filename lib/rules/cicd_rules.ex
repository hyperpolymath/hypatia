# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.Rules.CicdRules do
  @moduledoc """
  Primary Elixir CI/CD policy rules.

  Defines repository must-have rules, commit blocking conditions,
  auto-fix capabilities, CI/CD waste detection, and license validation.
  """

  # ---------------------------------------------------------------------------
  # Repository Must-Have Rules
  # ---------------------------------------------------------------------------

  @repo_must_have [
    %{file: "SECURITY.md", condition: :public_repo},
    %{file: ".github/dependabot.yml", condition: :has_dependencies},
    %{file: ".github/workflows/scorecard.yml", condition: :public_repo},
    # Top-level `permissions:` is a content requirement (every workflow file
    # must declare top-level `permissions:`), not a filename. It is checked
    # by Hypatia.Rules.WorkflowAudit.check_permissions/1, NOT by file-path
    # existence — the entry below is treated specially in `has_file?/2`.
    # Least privilege (contents: read), never read-all.
    %{
      file: "permissions: (top-level, least privilege)",
      condition: :all_workflows,
      kind: :content
    }
  ]

  def repo_must_have_rules, do: @repo_must_have

  def check_repo_requirements(repo_info) do
    Enum.flat_map(@repo_must_have, fn rule ->
      if requirement_applies?(rule.condition, repo_info) and
           not has_file?(repo_info, rule) do
        [%{missing: rule.file, condition: rule.condition}]
      else
        []
      end
    end)
  end

  defp requirement_applies?(:public_repo, info), do: Map.get(info, :visibility) == "public"
  defp requirement_applies?(:has_dependencies, info), do: Map.get(info, :has_deps, true)
  defp requirement_applies?(:all_workflows, _info), do: true

  # Content-only rules are handled by other rule modules (workflow_audit etc.)
  # and should never report missing-file findings here.
  defp has_file?(_info, %{kind: :content}), do: true

  defp has_file?(info, %{file: file}) do
    repo_path = Map.get(info, :repo_path)

    # Community-health files (SECURITY.md, CONTRIBUTING.md, …) are recognised
    # by GitHub in any of root, `.github/`, or `docs/`. Check all three so the
    # rule doesn't false-positive when SECURITY.md lives under `.github/`.
    cond do
      # Repo-rooted check: nested paths like `.github/dependabot.yml` can
      # only be confirmed via on-disk inspection. The root_files list is
      # not enough — without this the rule was a false-positive factory.
      is_binary(repo_path) and policy_file_present?(repo_path, file) ->
        true

      # Without a repo_path the listed files are all there is; accept the
      # same markup variants the on-disk check does (CodeRabbit on #883).
      Enum.any?(policy_file_candidates(file), &(&1 in Map.get(info, :files, []))) ->
        true

      true ->
        false
    end
  end

  # A policy document is satisfied by any markup the estate writes it in. The
  # estate's docs language is AsciiDoc, so `SECURITY.adoc` is the normal form;
  # requiring the literal `.md` made every such repo a HIGH "missing SECURITY.md"
  # (absolute-zero). OpenSSF Scorecard's Security-Policy check accepts the same
  # set. Non-document requirements (`.yml`) are matched exactly.
  @policy_markups ~w(.md .markdown .adoc .rst)

  @doc """
  Repo-relative paths that satisfy a requirement for `file`: every accepted
  markup of it, in the root, `.github/` or `docs/`. The single source of truth
  for "is this policy document present" — the Scorecard ingestor's
  Security-Policy check delegates here rather than keeping its own list.

  A `.md`, `.markdown`, `.adoc` or `.rst` extension is replaced with each of
  those extensions. Other extensions are kept unchanged. Candidate paths
  are returned without checking whether they exist.
  """
  def policy_file_candidates(file) do
    for name <- markup_variants(file), dir <- ["", ".github", "docs"] do
      if dir == "", do: name, else: Path.join(dir, name)
    end
  end

  @doc "True when any `policy_file_candidates/1` path exists under `repo_path`."
  def policy_file_present?(repo_path, file) do
    Enum.any?(policy_file_candidates(file), &File.exists?(Path.join(repo_path, &1)))
  end

  defp markup_variants(file) do
    if Path.extname(file) in @policy_markups do
      base = Path.rootname(file)
      Enum.map(@policy_markups, &(base <> &1))
    else
      [file]
    end
  end

  # ---------------------------------------------------------------------------
  # Commit Blocking Patterns
  # ---------------------------------------------------------------------------

  @blocked_patterns [
    # Lang-policy refresh 2026-05-25: TypeScript / ReScript / migrated-JS
    # all replaced by AffineScript (the estate's go-forward language).
    # TS ban (org policy 2026-04-30 for NEW files; existing TS grandfathered
    # while in-flight migration to AffineScript proceeds — see project
    # tracker `project_estate_ts_to_affinescript_2026_05_28.md`).
    # Path-prefix allowlist covers seven classes of legitimate `.ts` presence.
    # Two former classes were retired 2026-08-31, their unblock conditions met:
    # the avow telegram-bot Telegraf exemption (bot rewritten in AffineScript;
    # zero `.ts`/`.res` under telegram-bot/ on avow-protocol main) and the
    # affinescript bootstrap shims (`affinescript-deno-test/` is 100% `.affine`
    # everywhere it is tracked; `affinescript-cli/` is a permanent JS-only npm
    # front door, still carved out under the nodejs/javascript rules where its
    # files actually live). The `tsconfig.json` entry was dropped as dead: this
    # rule's glob is `*.ts`, so a `.json` path can never reach the allowlist.
    #
    # (1) Declaration files (`.d.ts`) — FFI/library type definitions are
    #     headers, not implementation; they're the boundary, not the code.
    #
    # (2) Interop targets — directories where we author non-TS code that
    #     EXPOSES our work to TS/Deno consumers (parallel to V-lang
    #     v-cartridge/v-adapter/v-bindings/v-client carve-out).
    #     Pattern: `*/bindings/deno/`, `*/bindings/typescript/`,
    #     `*/bindings/ts/`. Exemplar: `proven/bindings/deno/` (72 files
    #     exposing Idris2 ABI to Deno consumers).
    #
    # (3) Tooling configs — `vite.config.ts`, `vitest.config.ts`,
    #     `tsup.config.ts` are build orchestration, not application code.
    #
    # (4) Upstream forks not estate-authored — `rescript/` (ReScript
    #     compiler), `servers/` (third-party MCP servers),
    #     `repos-monorepo/` (mass aggregator), `linguist/` (GitHub's
    #     language classifier — TS in `samples/` is ML training data).
    #
    # (5) Archived repos — GitHub-archived repos cannot accept PRs;
    #     their TS is dormant. `hyperpolymath-archive/**`.
    #
    # (6) Vendored package-manager deps — `**/deps/` covers Elixir Mix
    #     vendored deps (canonical example: `tma-mark2/deps/phoenix_live_view/`
    #     ships Phoenix LiveView's authored TS). We don't own this code.
    #
    # (7) Editor-host extensions — `**/vscode/**` covers VSCode extension
    #     entry points (`extension.ts` lives under `editors/vscode/`,
    #     `extensions/vscode/`, or `clients/vscode/`). Blocked on the
    #     AffineScript VSCode-extension API binding (top-50 roadmap);
    #     carve-out unblocks the policy gate until bindings ship.
    %{
      id: :typescript_detected,
      glob: "*.ts",
      reason:
        "TypeScript banned in NEW code -- use AffineScript (org policy 2026-04-30; existing TS grandfathered while in-flight migration proceeds, see project_estate_ts_to_affinescript_2026_05_28)",
      # check_pattern uses String.contains?/2 so these entries match as
      # substrings anywhere in the file path — both directory prefixes
      # (e.g., "/bindings/deno/") and suffix patterns (e.g., ".d.ts",
      # "vite.config.ts") work uniformly.
      path_allow_prefixes: [
        # (1) Declaration files — FFI/library type definitions
        ".d.ts",
        # (2) Interop targets — TS/Deno consumer-facing bindings
        "/bindings/deno/",
        "/bindings/typescript/",
        "/bindings/ts/",
        # MCP/LSP adapter glue against TS-native SDKs: the documented
        # `cartridges/**/adapter/**` class in boj-server-cartridges (and
        # boj-server's 6 adapters), which names THIS list as its canonical
        # source of truth. Was never ported here — 44 phantom criticals
        # per cartridges PR (#602).
        "/adapter/",
        # (3) Tooling configs (matched as suffix substrings)
        "vite.config.ts",
        "vitest.config.ts",
        "tsup.config.ts",
        # (4) Upstream forks — not estate-authored; TS exists as vendored
        # upstream code or sample fixtures (linguist ships `.ts` files in
        # `samples/` as classification training data for its ML model).
        "rescript/",
        "servers/",
        "repos-monorepo/",
        "linguist/",
        # (5) Archived repos
        "hyperpolymath-archive/",
        # (6) Vendored package-manager deps — `deps/` is the canonical Elixir
        # Mix vendored-dep directory (also used by other tools that vendor
        # via that name). Exemplar: `tma-mark2/deps/phoenix_live_view/`
        # ships Phoenix LiveView's authored TS.
        "/deps/",
        # (7) Editor-host extensions — VSCode extension entry points target
        # the `vscode` extension-host API which AffineScript does not yet
        # bind. These are blocked on the AS-bindings top-50 roadmap; the
        # carve-out unblocks the gate until host-API bindings ship.
        # Exemplars: `*/editors/vscode/`, `*/extensions/vscode/`,
        # `*/clients/vscode/`. The bare `/vscode/` substring suffices since
        # `String.contains?/2` matches any path containing it.
        "/vscode/",
        # (8) CLAUDE.md documented exemptions not yet in this list
        "a2ml/bindings/deno/",
        "k9-svc/bindings/deno/",
        "lol/test/vitest.config.ts",
        "scripts/check-ts-allowlist.ts"
      ]
    },
    # ReScript ban (org policy 2026-05-25). In-flight estate migration
    # tracked under hyperpolymath/standards#252 + STEPS #260-#280.
    # Path-prefix allowlist covers six classes of legitimate `.res` /
    # `.resi` presence (mirrors the TS canon adapted for ReScript). The former
    # bootstrap-shim and Telegraf classes were retired 2026-08-31: both
    # directories are 100% AffineScript on main and neither ever tracked a
    # `.res` file, so removal changes no scan outcome.
    #
    # (1) Tooling configs — `bsconfig.json`, `*.config.res` are build
    #     orchestration, not application code.
    # (2) Upstream forks not estate-authored — `rescript/` (compiler),
    #     `servers/`, `repos-monorepo/`, `linguist/` (samples are ML
    #     training data).
    # (3) Archived repos — `hyperpolymath-archive/**` cannot accept PRs.
    # (4) Vendored package-manager deps — `**/deps/**`, `**/node_modules/**`.
    # (5) Editor-host extensions — `**/vscode/**` blocked on the
    #     AffineScript VSCode-extension API binding (top-50 roadmap).
    # (6) Compiled output — `**/lib/js/**`, `**/lib/es6/**`, `**/lib/bs/**`
    #     are bsc compilation targets, not source.
    %{
      id: :rescript_detected,
      glob: "*.res",
      reason:
        "ReScript banned -- use AffineScript (org policy 2026-05-25; see #57 migration assistant; in-flight migration tracked under standards#252)",
      path_allow_prefixes: [
        # (1) Tooling configs
        "bsconfig.json",
        ".config.res",
        # (1b) BoJ cartridge panels — the ReScript counterpart of the TS
        # `cartridges/**/adapter/**` exemption class (#602).
        "/panels/",
        # (2) Upstream forks
        "rescript/",
        "servers/",
        "repos-monorepo/",
        "linguist/",
        # (3) Archived
        "hyperpolymath-archive/",
        # (4) Vendored deps
        "/deps/",
        "/node_modules/",
        # (5) Editor-host extensions
        "/vscode/",
        # (6) Compiled output
        "/lib/js/",
        "/lib/es6/",
        "/lib/bs/"
      ]
    },
    %{
      id: :rescript_interface_detected,
      glob: "*.resi",
      reason:
        "ReScript banned -- use AffineScript (org policy 2026-05-25; see #57 migration assistant; in-flight migration tracked under standards#252)",
      path_allow_prefixes: [
        # Same six classes as :rescript_detected
        "bsconfig.json",
        ".config.res",
        "/panels/",
        "rescript/",
        "servers/",
        "repos-monorepo/",
        "linguist/",
        "hyperpolymath-archive/",
        "/deps/",
        "/node_modules/",
        "/vscode/",
        "/lib/js/",
        "/lib/es6/",
        "/lib/bs/"
      ]
    },
    # Node.js / npm ban (org policy 2026-05-25). Matches `package-lock.json`
    # as the canonical npm-toolchain signal. In-flight estate migration to
    # Deno tracked under hyperpolymath/standards#253 + STEPS #261-#275.
    # Path-prefix allowlist covers eight classes of legitimate lockfile
    # presence:
    #
    # (1a) VSCode extension host-required — `**/vscode/**` (segment match);
    #      VSCode extension toolchain runs under Node, so its lockfile is
    #      contractually required by the host (parallel to TS class 9).
    # (1b) VSCode-* extension repos / subdirs — `vscode-` substring covers
    #      `vscode-extension/`, `editors/vscode-007/`, repo-root manifests
    #      for `vscode-a2ml`, `vscode-k9` etc. Same host-required rationale
    #      as (1a); separate prefix because the path segment varies.
    # (1c) tree-sitter grammar npm-publish targets — `tree-sitter-` substring
    #      covers `tree-sitter-a2ml/`, `tree-sitter-k9/`,
    #      `editors/tree-sitter-ephapax/` etc. Class C consumer artifact:
    #      tree-sitter grammars ship via npm with `node-gyp` native binding
    #      because consumers (Atom/Neovim/VSCode) link the native addon.
    # (2) npm front door — `affinescript-cli/` is the permanent npm
    #     distribution shim for the AffineScript toolchain (downloads the
    #     pinned native binary, SHA-256-verifies it, caches, execs).
    #     Deliberately runtime-agnostic JS; reframed 2026-08-31 from
    #     "bootstrap shim" when the test harness finished self-hosting
    #     (`affinescript-deno-test/` dropped — 100% `.affine` now).
    # (3) Upstream forks not estate-authored — `rescript/`, `servers/`,
    #     `repos-monorepo/`, `linguist/`.
    # (4) Archived repos — `hyperpolymath-archive/**`.
    # (5) Vendored package-manager deps — `**/deps/**`, `**/node_modules/**`,
    #     `**/.lake/**` (Lean4 vendored), `**/office-addin/**` (Office.js
    #     host-required), `**/bindings/{javascript,typescript}/**`
    #     (consumer-facing estate exports).
    # (6) Example/test fixtures — `**/example/**`, `**/examples/**`,
    #     `**/test-fixtures/**`, `**/fixtures/**` may legitimately ship
    #     a lockfile demonstrating an npm consumer.
    %{
      id: :nodejs_detected,
      glob: "package-lock.json",
      reason:
        "npm lockfile not permitted here -- use Bun (`bun install`, bun.lock). JS runtime preference order: bun, then deno, then pnpm; npm only as a last resort when bun, deno and pnpm are all impossible (standards docs/JS-RUNTIME-POLICY.adoc)",
      path_allow_prefixes: [
        # (1a) VSCode extension host-required (/vscode/ as path segment)
        "/vscode/",
        # (1b) VSCode-* extension repos / subdirs (vscode-extension/, vscode-007/,
        #      vscode-a2ml, vscode-k9, etc. — host-required toolchain runs under
        #      Node; lockfile is contractually required by the VSCode extension
        #      host). Substring match covers paths like editors/vscode-007/ +
        #      repo-root manifests for vscode-* extension repos.
        "vscode-",
        # (1c) tree-sitter grammar npm-publish targets — these ship via npm
        #      with `node-gyp` native binding because every tree-sitter
        #      consumer (Atom, Neovim's nvim-treesitter, VSCode TextMate, etc.)
        #      links against the native addon. Class C: npm-publishable
        #      consumer artifact, NOT estate-internal npm toolchain use.
        "tree-sitter-",
        # (2) npm front door (permanent distribution shim)
        "affinescript-cli/",
        # (3) Upstream forks
        "rescript/",
        "servers/",
        "repos-monorepo/",
        "linguist/",
        # (4) Archived
        "hyperpolymath-archive/",
        # (5) Vendored deps
        "/deps/",
        "/node_modules/",
        # (5a) Vendored Lake (Lean4) packages — `.lake/packages/**` mirrors the
        #      `/deps/` carve-out class for Lean4's package manager
        "/.lake/",
        # (5b) Office add-in host-required toolchain (Office.js extensions
        #      ship via npm because the Office host loads `.js` from a
        #      Node-packaged manifest). Parallel to VSCode extension carve-out.
        "/office-addin/",
        # (5c) Estate "bindings/{javascript,typescript,rescript,deno}/"
        #      subdirs are consumer-facing exports of estate-internal proven
        #      libraries to npm-consuming downstreams (parallel to
        #      /bindings/deno/ under :typescript_detected). NOT
        #      estate-internal npm use. The rescript variant is
        #      host-required for the rescript-to-js compile chain (same
        #      pattern as JS/TS consumer exports, just produced from .res
        #      sources). Surfaced during standards#275 STEP 7 closeout
        #      estate-wide scan (proven-servers/bindings/rescript/ was the
        #      single uncarved hit).
        "/bindings/javascript/",
        "/bindings/typescript/",
        "/bindings/rescript/",
        # (6) Example / test fixtures
        "/example/",
        "/examples/",
        "/test-fixtures/",
        "/fixtures/"
      ]
    },
    # Unnecessarily-JavaScript ban (org policy 2026-05-25). Per policy,
    # JavaScript is *allowed* where AffineScript cannot reach, so this rule
    # targets the gap between current AS bindings and current JS usage —
    # i.e., JS that COULD be AS today but isn't. In-flight estate migration
    # tracked under hyperpolymath/standards#254 + STEPS #263-#277.
    #
    # SHIP MODE: HARD-BLOCK at rule level; per-PR exemption via inline
    # `// hypatia: allow cicd_rules/javascript_detected -- <reason>`
    # pragmas. The WARNING-first option (umbrella#254 STEP 1 design
    # question) was decided in favour of HARD-BLOCK + extensive carve-outs;
    # see #263 for rationale.
    #
    # Path-prefix allowlist covers eight classes of legitimate `.js` / `.jsx`:
    #
    # (1) Host-required by ecosystem — MCP servers, plugin entry points
    #     where JS is the host contract. Exemplars: `mcp-bridge/`,
    #     `**/plugins/**`.
    # (2) Tooling configs — `*.config.js`, `*.config.cjs`, `*.config.mjs`
    #     are build orchestration.
    # (3) npm front door — `affinescript-cli/` ships permanent
    #     runtime-agnostic JS (the npm distribution shim for the native
    #     binary); reframed 2026-08-31 from "bootstrap shim" when the test
    #     harness self-hosted (`affinescript-deno-test/` dropped).
    # (4) Upstream forks — `rescript/`, `servers/`, `repos-monorepo/`,
    #     `linguist/` (samples are ML training data).
    # (5) Archived repos — `hyperpolymath-archive/**`.
    # (6) Vendored package-manager deps — `**/deps/**`, `**/node_modules/**`.
    # (7) Compiled output — `**/out/**`, `**/lib/js/**`, `**/.deno/**`
    #     are AS / RS compile targets.
    # (8) Host extension entry — `**/vscode/**`, `**/extensions/vscode/**`
    #     parallel to TS class 9 (blocked on AS VSCode-extension API).
    %{
      id: :javascript_detected,
      glob: "*.js",
      reason:
        "Unnecessarily-JavaScript banned in NEW code -- use AffineScript where bindings exist; existing JS grandfathered while in-flight migration proceeds (org policy 2026-05-25; tracked under standards#254). To suppress for an MCP/plugin-host case, use inline pragma.",
      path_allow_prefixes: [
        # (1) Host-required by ecosystem
        "mcp-bridge/",
        "/plugins/",
        # (2) Tooling configs
        ".config.js",
        ".config.cjs",
        ".config.mjs",
        # (3) npm front door (permanent distribution shim)
        "affinescript-cli/",
        # (4) Upstream forks
        "rescript/",
        "servers/",
        "repos-monorepo/",
        "linguist/",
        # (5) Archived
        "hyperpolymath-archive/",
        # (6) Vendored deps
        "/deps/",
        "/node_modules/",
        # (7) Compiled output
        "/out/",
        "/lib/js/",
        "/.deno/",
        # (8) Host extension entry
        "/vscode/",
        "/extensions/vscode/"
      ]
    },
    %{
      id: :javascript_jsx_detected,
      glob: "*.jsx",
      reason:
        "Unnecessarily-JavaScript (JSX) banned in NEW code -- use AffineScript where bindings exist (org policy 2026-05-25; tracked under standards#254).",
      path_allow_prefixes: [
        # Same classes as :javascript_detected, minus the npm front door —
        # no JSX belongs in affinescript-cli/
        "mcp-bridge/",
        "/plugins/",
        ".config.js",
        ".config.cjs",
        ".config.mjs",
        "rescript/",
        "servers/",
        "repos-monorepo/",
        "linguist/",
        "hyperpolymath-archive/",
        "/deps/",
        "/node_modules/",
        "/out/",
        "/lib/js/",
        "/.deno/",
        "/vscode/",
        "/extensions/vscode/"
      ]
    },
    # Added 2026-05-28 (audit gap §5.8): npx / npm-run in CI run-blocks
    # bypasses the lockfile-based npm detection. `npx <pkg>` downloads
    # the package fresh each run; `npm run <script>` re-enters the npm
    # toolchain even on repos that don't ship a package-lock.json.
    # Both are npm-ban evasion. Match either at line start or after a
    # shell separator, with a word boundary to avoid prefix collisions
    # (`npxyz`, `npmrc`). Quoted/flow separators count too: KYAML is a
    # YAML subset and `.github/copilot/coding-agent.yml` is written in
    # flow style, so `command: "npx"` is an executable command value,
    # not prose (quoted grep/echo arguments are masked below).
    %{
      id: :npx_in_workflow,
      pattern: ~r/(?:^|[\s;&|"'\[{,:])(?:npx|npm[[:space:]]+run)\b/m,
      reason:
        "npx / `npm run` in CI -- use `bunx` or `bun run` instead. JS runtime preference order: bun, then deno, then pnpm; npm only as a last resort when bun, deno and pnpm are all impossible (standards LANGUAGE-POLICY §1.3)",
      applies_to: ["*.yml", "*.yaml", "*.sh", "Justfile", "Mustfile"],
      # The ban's own enforcers (echidna scripts/ban-npm.sh) name npx inside a
      # quoted grep pattern or an echo message; that is text, not execution.
      # Only those quoted arguments are masked before matching, never the whole
      # line: `echo "npx is banned" && npx foo` still fires on the real npx.
      mask_quoted_args_of: ~w(grep egrep rg echo printf),
      # In YAML only executable values count: a step named "npx checks"
      # is metadata, while `command: "npx"` and run-block lines execute.
      yaml_executable_only: true
    },
    %{id: :golang_detected, glob: "*.go", reason: "Go banned -- use Rust"},
    # Python ban is total — no exceptions (the former SaltStack carve-out
    # was removed by org policy 2026-05-18). ScannerSuppression also
    # hard-refuses to suppress cicd_rules/banned_language_file.
    %{id: :python_detected, glob: "*.py", reason: "Python banned -- use Julia/Rust"},
    # V-lang ban (org policy 2026-05-28). Estate default for APIs/FFIs/
    # gateways/client SDKs is Zig; Idris2 owns ABIs. Path-prefix
    # allowlist covers four classes of legitimate `.v` presence:
    #
    # (1) R&D carve-out — the V-language ecosystem itself:
    #   - developer-ecosystem/v-ecosystem/**
    #
    # (2) Toolchain installers — how V gets onto developer machines:
    #   - asdf-augmenters/asdf-plugin-collection/plugins/vlang/**
    #   - hyperpolymath-archive/asdf-vlang-plugin/**
    #   - hyperpolymath-archive/v-deno/** (archived V-lang Deno FFI bridge)
    #
    # (3) Interop targets — directories where we author non-V code that
    #     EXPOSES our work to V consumers (we don't write V; we may
    #     ship a sample `.v` showing V usage). Pattern: `*v-cartridge*`,
    #     `*v-adapter*`, `*v-bindings*`, `*v-client*`. The repo's README
    #     in such a directory must declare "We target V from non-V code"
    #     for the carve-out to apply. See feedback-vlang-interop-carveout
    #     in operator memory for the full rule.
    #   - */v-cartridge*/, */v-adapter*/, */v-bindings*/, */v-client*/
    #
    # (4) Archived repos — GitHub-archived repos can't accept PRs so
    #     their V content is dormant. Add the repo's path-prefix on
    #     discovery; `polystack/` is the only one known 2026-05-28.
    #   - polystack/
    #
    # (5) Coq + Verilog disambiguation — `.v` is also Coq's and
    #     Verilog's source extension; the following paths house proof
    #     scripts / hardware test fixtures and must be preserved:
    #   - /formal/**, /theories/**, /proofs/coq/**,
    #     /proofs/canonical-proof-suite/**, /proofs/verification/coq/**,
    #     /academic/formal-verification/**, /docs/proofs/**,
    #     /fixtures/code_safety/** — Coq
    #   - /HOL/examples/PSL/** — Verilog test files
    #   - /linguist/samples/** — github-linguist language-detection samples
    #   - /echidna/examples/**, /echidna/tests/live_goals/** — Coq proof
    #     examples co-located with echidna's prover tooling
    %{
      id: :vlang_detected,
      glob: "*.v",
      reason:
        "V-lang banned -- use Zig for APIs/FFIs/gateways/SDKs, Idris2 for ABIs (org policy 2026-05-28)",
      path_allow_prefixes: [
        # (1) R&D carve-out
        "developer-ecosystem/v-ecosystem/",
        # (2) Toolchain installers + archived V tooling
        "asdf-augmenters/asdf-plugin-collection/plugins/vlang/",
        "hyperpolymath-archive/asdf-vlang-plugin/",
        "hyperpolymath-archive/v-deno/",
        # (3) Interop targets (we expose our work to V consumers)
        "/v-cartridge",
        "/v-adapter",
        "/v-bindings",
        "/v-client",
        # (4) Archived repos
        "polystack/",
        # (5) Coq + Verilog
        "/formal/",
        "/theories/",
        "/proofs/coq",
        "/proofs/canonical-proof-suite/",
        "/proofs/verification/coq/",
        "/academic/formal-verification/",
        "/docs/proofs/",
        "/fixtures/code_safety/",
        # No leading slash on the four below: these repos' paths arrive
        # repo-root-relative ("echidna/examples/x.v"), which a leading-slash
        # substring can never match; slash-less entries match both the
        # relative and absolute-runner-path shapes.
        "linguist/samples/",
        "HOL/examples/PSL/",
        "echidna/examples/",
        "echidna/tests/live_goals/"
      ]
    },
    %{
      id: :vmod_detected,
      glob: "v.mod",
      reason: "V-lang `v.mod` manifest banned -- use Zig `build.zig.zon` (org policy 2026-05-28)",
      path_allow_prefixes: [
        "developer-ecosystem/v-ecosystem/",
        "asdf-augmenters/asdf-plugin-collection/plugins/vlang/",
        "hyperpolymath-archive/asdf-vlang-plugin/",
        "hyperpolymath-archive/v-deno/",
        # Interop target may carry a v.mod alongside its `.v` consumer-facing example
        "/v-cartridge",
        "/v-adapter",
        "/v-bindings",
        "/v-client",
        # Archived repos
        "polystack/"
      ]
    },
    # Added 2026-05-28 (audit gap §5.2): catches V-lang invocation in CI
    # workflow run-blocks even when no `.v` / `v.mod` file is tracked.
    # Matches `v build` / `v test` / `v run` as a whole command at line
    # start or after a shell separator (`&&`/`||`/`;`/`|`/newline). The
    # word-boundary anchor and the `[[:space:]]` lookahead prevent false
    # positives on `vbuild`, `vector`, `verify`, etc.
    %{
      id: :v_build_in_ci,
      pattern: ~r/(?:^|[\s;&|])v[[:space:]]+(build|test|run|install)\b/m,
      reason:
        "V-lang banned (org policy 2026-04-10) -- migrate `v <cmd>` to `zig <cmd>` (see v-ecosystem carve-outs in :vlang_detected for exemption paths)",
      applies_to: ["*.yml", "*.yaml", "*.sh", "Justfile", "Mustfile"],
      path_allow_prefixes: [
        "developer-ecosystem/v-ecosystem/",
        "asdf-augmenters/asdf-plugin-collection/plugins/vlang/",
        "hyperpolymath-archive/asdf-vlang-plugin/",
        "hyperpolymath-archive/v-deno/",
        "/v-cartridge",
        "/v-adapter",
        "/v-bindings",
        "/v-client",
        "polystack/"
      ]
    },
    %{id: :makefile_detected, glob: "Makefile", reason: "Makefiles banned -- use justfile"},
    # Jekyll banned 2026-05-25 — estate uses `hyperpolymath/casket-ssg`
    # (Haskell SSG) for GitHub Pages. The pre-existing :irrelevant_jekyll
    # waste pattern below catches Jekyll workflows in non-Jekyll repos;
    # these new entries flag the Jekyll-specific filenames everywhere
    # they appear, so the GHA workflow is caught EVEN IF a repo also
    # carries a stale _config.yml / Gemfile pair that previously made
    # the waste pattern's "irrelevant" check return false.
    %{
      id: :jekyll_workflow_detected,
      glob: "jekyll.yml",
      reason:
        "Jekyll banned -- migrate GitHub Pages to casket-ssg (hyperpolymath/casket-ssg). See affinescript/.github/workflows/casket-pages.yml for the canonical pattern."
    },
    %{
      id: :jekyll_gh_pages_workflow_detected,
      glob: "jekyll-gh-pages.yml",
      reason:
        "Jekyll banned -- migrate GitHub Pages to casket-ssg (hyperpolymath/casket-ssg). See affinescript/.github/workflows/casket-pages.yml for the canonical pattern."
    },
    %{
      id: :jekyll_config_detected,
      glob: "_config.yml",
      reason:
        "Jekyll banned -- _config.yml is Jekyll's site config. Migrate to casket-ssg (hyperpolymath/casket-ssg)."
    },
    %{
      id: :gemfile_detected,
      glob: "Gemfile",
      reason:
        "Gemfile banned (no Ruby/Jekyll in estate) -- if this is for Jekyll, migrate to casket-ssg (hyperpolymath/casket-ssg). If for non-Jekyll Ruby, file an exemption request: Ruby itself is not in the allowed-language table."
    },
    # CANONICAL DETECTION: this entry mirrors WH004 in workflow_hardening.ex
    # for the fast-path commit-gate. WH004 is the authoritative scanner
    # (per audit 2026-05-28 Part 3.1) — its regex + exempt-slug logic
    # is the source of truth. workflow_audit/check_unpinned_actions
    # delegates to WH004. Any rule-logic change should land in WH004
    # first; this entry follows.
    %{
      id: :unpinned_action,
      pattern: ~r/uses:\s+[a-zA-Z0-9_.-]+\/[a-zA-Z0-9_.\/-]+@(v[0-9][a-zA-Z0-9.-]*|main|master)/,
      reason:
        "GitHub Actions and reusable workflows must be SHA-pinned (canonical detection: WH004 in workflow_hardening.ex)"
    },
    # COMPLEMENT to :unpinned_action — catches the OPPOSITE failure mode where
    # the pin is a SHA-shaped string but the SHA doesn't actually exist on the
    # upstream action repo (gh api repos/<org>/<action>/commits/<sha> -> 422).
    #
    # Discovered 2026-05-30 estate audit: ~67 fake SHA pairs across ~50 repos
    # (11% fabrication rate across 372 unique pins). All confirmed via
    # `gh api commits/<sha> -> 422`. Pattern: partial-prefix corruption — the
    # first 8-20 hex chars match a real release's SHA, the suffix is
    # fabricated, slipping past visual review. Almost certainly a single AI
    # hallucination event that got copy-pasted across the estate.
    #
    # Static-list approach: enumerates the 25 known fake SHAs from the
    # 2026-05-30 audit. Inert until uncommented, but blocks regression if
    # any of them propagates into NEW files. For proactive detection of
    # FUTURE fakes, see the design note in
    # `project_estate_fake_action_sha_punch_list_2026_05_30.md` — a `mix
    # hypatia.verify_action_shas` task is the right shape for that
    # (requires network access; can't be a static regex rule).
    #
    # Substitution map for replacement SHAs lives in the punch-list memory
    # entry above; each fake has a documented version-faithful real SHA.
    %{
      id: :known_fake_action_sha,
      pattern:
        ~r/@(7ab2955eb728f5440978d7b4f723a50dea1f3608|5a67e1a1dd86cae5e5bef84e2da5060406a66c07|5fae568d37c3b73e0e4ca63d4e2c4e324a2b3497|dd344bc1cec854a9b55c2b857c28b688010e4fce|ea165f8d65b6db9a8b71b5c2d1a090c0daf9c8bb|65c79d7f54e76e4e3c7a8f34db0f4ac8b515c478|49933ea5288caeca8642195f2b846b8bbe245a93|1d0ff469b7ec7b3cb9d8673fde0c81c483a26c6c|8a8ef8526528d8a4ff3e2c90be08e25ef8efbd9b|37835157ba6190a612501a35f7959b8eb3009581|80e8293c5aaa80faf9b3e8fde13b80c04073d7ab|8a83df83c66e0b5c7ee6b3cd5636dd2d2c0c7c56|7ee2e0fdffec27d19ccbb8fb3dcf8a83b9d7f9e8|b2f9ef845756500b97acbdaf5c1dd4e9c1d15734|6624720a57d4c312633c7b953db2f2da5bcb4c3a|ea9e4e37992a54ee68a9571571f9a567d8f90f78|a4784f2dad6682d68cce8299ef20b1ca931bbdfb|ad397744b0d591a723ab90405b7247fac0e6b8db|e2bb9c9574c8527c28e4a102d0f2cb9e8efe9c0d|909cc5acb0135c37a79510dd77767e217930de55|9db7efd2d8d10d73081f64624f472263a3d12f20|61df2da039798545a278151ba52240239f604b71|5304e04ea2b1555a004402327ce0988b1f48fa1d|53eca37a5015e5c7075c3d9b4b08705001f35835|b5a3d9d107a26590ff7e9e6eddc6f0acff786aff)\b/,
      reason:
        "Known-fabricated action SHA pin — `gh api commits/<sha>` returns 422. Replace with the version-faithful real SHA per the substitution map in `project_estate_fake_action_sha_punch_list_2026_05_30.md`. These were caught in the 2026-05-30 estate audit (~67 fakes / 11% fabrication rate); the partial-prefix corruption pattern slips past visual review.",
      applies_to: ["*.yml", "*.yaml"]
    },
    %{
      id: :missing_permissions,
      # Hypatia.Rules.scan_workflow/2 applies this via WorkflowAudit.
      # A path-only commit check cannot inspect job-level permissions.
      reader: :workflow_permissions,
      reason: "Workflows must declare permissions"
    },
    %{
      id: :missing_spdx,
      pattern: ~r/^# SPDX-License-Identifier:/m,
      negative: true,
      reason: "Files must have SPDX headers"
    },
    # --- Rules derived from 2026-03-16 session dogfooding ---
    %{
      id: :agpl_license,
      pattern: ~r/SPDX-License-Identifier:\s*AGPL-3\.0/,
      reason: "AGPL-3.0 replaced by MPL-2.0",
      exception_repos: ["game-server-admin", "idaptik", "airborne-submarine-squadron"]
    },
    %{
      id: :innerhtml_usage,
      pattern: ~r/\.innerHTML\s*=|document\.write\(/,
      reason: "innerHTML/document.write banned -- use rescript-dom-mounter SafeDOM",
      applies_to: ["*.js", "*.res"]
    },
    %{
      id: :eval_in_shell,
      pattern: ~r/\beval\b/,
      reason:
        "eval banned in shell scripts and workflow run-blocks -- use direct expansion or arrays; a shell command built from environment values is an injection risk",
      applies_to: ["*.sh", "*.yml", "*.yaml"],
      strip_yaml_comments: true,
      # C4: comments describing a payload or a usage example are prose, not
      # execution (standards#936/#939: every comment-line hit was a false positive).
      skip_comment_lines: true,
      # In YAML only run/command values and run-block lines are shell;
      # a step named "Check eval is banned" must not fire.
      yaml_executable_only: true
    },
    # --- Scanner-derived rule (2026-09-01) -----------------------------
    #
    # Flagged INDEPENDENTLY by both CodeRabbit and Codacy across estate PRs.
    # Two scanners agreeing is the strongest signal the C2 triage gate can
    # get, the fix is mechanical, and it matches the estate's own lockfile
    # doctrine -- which is why this was picked as the proof-of-concept rule
    # over the higher-volume "SHA-pin your actions" advice. That advice was
    # REJECTED: it contradicts the standing owner ruling that
    # `sha_pinning_required` is OFF and `actions.lock` IS the pin (C1).
    #
    # A bare `bun install` lets CI resolve versions OUTSIDE the lockfile.
    # That is the same defect class as the `actions.lock` version drift
    # which is the estate's dominant startup_failure killer -- CI runs
    # something the lockfile never sanctioned, and nothing says so.
    #
    # `applies_to` is MANDATORY, not decorative: scan_content_patterns/1
    # filters on `Map.has_key?(p, :applies_to)`, so a rule without one is
    # silently inert -- it looks complete in this table and can never fire.
    # Six existing entries are dead this way. The four globs cover both the
    # root `.github/workflows/` and the nested monorepo copies, mirroring
    # `workflow_file?/1`.
    #
    # `skip_comment_lines` honours C4 (no matching inside comments). This
    # repo has already shipped that defect once -- the `unwrap` rule matched
    # commented-out code -- and a commented-out CI step is exactly where a
    # bare `bun install` survives.
    %{
      id: :install_without_frozen_lockfile,
      pattern: ~r/\bbun\s+install\b(?![^\n]*--frozen-lockfile)/,
      reason:
        "CI installs must be `bun install --frozen-lockfile` -- a bare install resolves outside the lockfile and can run versions the lockfile never sanctioned",
      applies_to: [
        ".github/workflows/*.yml",
        ".github/workflows/*.yaml",
        "**/.github/workflows/*.yml",
        "**/.github/workflows/*.yaml"
      ],
      skip_comment_lines: true,
      strip_yaml_comments: true
    },
    %{
      id: :download_then_run_shell,
      pattern: ~r/\b(curl|wget)\b[^\n|;]*\|\s*(sh|bash)\b/,
      reason: "download-then-run banned -- verify checksum/signature before execution",
      applies_to: ["*.sh", "*.yml", "*.yaml"],
      # C4: comments describing a payload or a usage example are prose, not
      # execution (standards#936/#939: every comment-line hit was a false positive).
      skip_comment_lines: true
    },
    %{
      id: :js_insecure_random_security_context,
      pattern: ~r/(?i)\b(session|token|nonce|secret|auth|csrf)\w*\b\s*[:=][^\n]*Math\.random\(/,
      reason:
        "Math.random in security-sensitive context -- use crypto.randomUUID/getRandomValues",
      applies_to: ["*.js", "*.ts"]
    },
    %{
      id: :hardcoded_tmp,
      pattern: ~r/["'\/]tmp\//,
      # Two cures with OPPOSITE requirements (CWE-377). A pid/state file must
      # be re-findable by the next invocation, so mktemp is wrong for it; a
      # scratch file must not be predictable, so mktemp is right for it.
      reason:
        "Hardcoded /tmp/ path (CWE-377: predictable, shared, symlink-attackable). " <>
          "Pid/state/log files: use a per-user dir, " <>
          "${XDG_RUNTIME_DIR:-${XDG_STATE_HOME:-$HOME/.local/state}}/<app>/ " <>
          "(mktemp is wrong here: the next run cannot find the file). " <>
          "Scratch files: mktemp -d with no /tmp template, plus trap 'rm -rf' EXIT.",
      applies_to: ["*.sh"],
      exception: "Containerfile",
      # A comment naming /tmp is documentation, and a mktemp call is the
      # rule's own cure (its random name defeats the predictable-path attack
      # even under an explicit /tmp template). Flagging either sends people
      # back into the alert they just fixed.
      skip_comment_lines: true,
      skip_if_line_matches: ~r/\bmktemp\b/
    },
    %{
      id: :template_placeholder,
      pattern: ~r/\{\{(REPO|OWNER|FORGE|AUTHOR)\}\}/,
      reason: "Unfilled RSR template placeholder",
      exception: "rsr-template-repo"
    },
    %{
      id: :deno_all_perms,
      pattern: ~r/deno\s+run\s+-A\b/,
      reason: "Deno -A (all permissions) banned -- use specific --allow-* flags"
    },
    # Added 2026-05-28 (audit gap §5.3): HTTP URLs in docs/prose files.
    # `js_http_url_in_code`, `ncl_http_url`, `erlang_insecure_httpc`
    # cover code contexts; this rule covers Markdown/AsciiDoc/RST where
    # human readers click links. Excludes localhost-class hosts and the
    # `http://www.w3.org/...` XML-namespace pattern (which is identifier-
    # only, not a navigable URL). Severity :medium (advisory; flagrant
    # uses become RFC-9116 / RSR violations).
    #
    # Only a URL with a public dotted host can be "upgraded to https", so the
    # host must contain a dot and must not be reserved (RFC 2606/6761:
    # example[.com|.org|.net], *.example, *.test, *.invalid, *.localhost, plus
    # *.local and *.internal). That excludes placeholders (`http://<SERVER_IP>`),
    # single-label service names (`http://julia-ml:9000` on a docker network)
    # and fragments like `http://+` — every one a false positive on echidna.
    # Verbatim licence texts under LICENSES/ are not the repo's to edit.
    %{
      id: :http_in_docs,
      pattern:
        ~r/\bhttp:\/\/(?!localhost(?![\w.-])|127\.0\.0\.1|0\.0\.0\.0|::1|www\.w3\.org\/|(?:[\w-]+\.)*example(?:\.(?:com|org|net))?(?![\w.-])|[\w.-]+\.(?:test|invalid|localhost|local|internal)(?![\w.-]))[A-Za-z0-9-]+\.[A-Za-z0-9.-]*[A-Za-z]/,
      reason:
        "HTTP URL in prose -- estate policy mandates HTTPS in docs (use https:// or, if intentional, add an inline `<!-- hypatia:ignore http_in_docs -- <reason> -->` pragma)",
      applies_to: ["*.md", "*.adoc", "*.rst", "*.txt"],
      path_allow_prefixes: ["LICENSES/"]
    },
    %{
      id: :mu_plugin_no_guard,
      pattern: ~r/define\(\s*['"]WP_DEBUG['"]/,
      reason: "WordPress mu-plugins must guard constants with defined() check",
      applies_to: ["*/mu-plugins/*.php"]
    }
  ]

  def blocked_patterns, do: @blocked_patterns

  def check_commit_blocks(files_changed) do
    Enum.flat_map(@blocked_patterns, fn pattern ->
      matches = check_pattern(pattern, files_changed)

      if matches != [],
        do: [%{rule: pattern.id, reason: pattern.reason, files: matches}],
        else: []
    end)
  end

  defp check_pattern(%{glob: glob} = pattern, files) do
    suffix = String.replace(glob, "*", "")
    allow_prefixes = Map.get(pattern, :path_allow_prefixes, [])

    files
    |> Enum.filter(fn f -> String.ends_with?(f, suffix) end)
    |> Enum.reject(fn f -> Enum.any?(allow_prefixes, &String.contains?(f, &1)) end)
  end

  defp check_pattern(%{pattern: _regex}, _files), do: []
  defp check_pattern(%{reader: :workflow_permissions}, _files), do: []

  @doc """
  Scans `repo_path` with the rules in `@blocked_patterns` that define both a
  regex `pattern` and `applies_to` globs.

  Scans files beneath `repo_path`, excluding `.git` directories, that match each
  rule's `applies_to` globs and emits one finding for each matching line. Honours:

    * `path_allow_prefixes` — substring match against the relative file
      path (mirrors the glob-pattern behaviour).
    * `exception` — single-substring exemption against the relative
      path (covers the existing `Containerfile` / `rsr-template-repo`
      style entries).
    * `exception_repos` — list of repo names; if any matches the basename
      of `repo_path`, the rule is skipped for this scan.
    * `negative: true` — emits one finding at line 1 when the regex is absent.
    * `skip_comment_lines: true` — ignores matching lines whose first
      non-whitespace characters are `#` or `//`.
    * `skip_if_line_matches: ~r/.../` — ignores matching lines that also
      match this regex (a rule's own remediation, e.g. `mktemp`).
    * `mask_quoted_args_of: [cmd, ...]` — blanks quoted arguments of the
      named commands (`echo "npx"` → `echo ""`) before matching, so text
      that only *names* a banned tool is not reported while an executable
      use elsewhere on the same line still is.
    * `strip_yaml_comments: true` — removes unquoted YAML comments before
      matching while preserving the original line numbers and finding text.
    * `yaml_executable_only: true` — in `.yml`/`.yaml` files, only
      `run:`/`command:` scalar values and the lines of a `run:` block
      scalar are matched; names and other metadata are not shell.
    * Inline pragma — `hypatia:ignore <rule_id>` on a matching line or the
      immediately preceding line suppresses that finding.

  Activates these previously-dormant rules: :innerhtml_usage,
  :eval_in_shell, :download_then_run_shell, :hardcoded_tmp,
  :template_placeholder, :deno_all_perms, :v_build_in_ci (#383),
  :npx_in_workflow (#383), :http_in_docs (#383), and
  :install_without_frozen_lockfile.

  Returns a list of findings:
    [%{rule: :rule_id, severity: "medium", reason: "...", file: "rel/path",
       line: N, match: "..."}]
  """
  def scan_content_patterns(repo_path) do
    repo_name = Path.basename(repo_path)
    files = repository_files(repo_path)

    @blocked_patterns
    |> Enum.filter(fn p -> Map.has_key?(p, :pattern) and Map.has_key?(p, :applies_to) end)
    |> Enum.flat_map(fn rule -> scan_one_content_rule(rule, repo_path, repo_name, files) end)
  end

  defp scan_one_content_rule(rule, repo_path, repo_name, files) do
    exception_repos = Map.get(rule, :exception_repos, [])

    if repo_name in exception_repos do
      []
    else
      rule
      |> matching_files(files)
      |> Enum.flat_map(fn rel -> scan_one_file(rule, repo_path, rel) end)
    end
  end

  defp repository_files(repo_path), do: walk_repository_files(repo_path, "")

  defp walk_repository_files(path, relative_path) do
    case Hypatia.Walk.ls(path) do
      {:ok, entries} ->
        entries
        |> Enum.sort()
        |> Enum.flat_map(fn entry ->
          abs = Path.join(path, entry)
          rel = Path.join(relative_path, entry)

          if entry == ".git" do
            []
          else
            case File.lstat(abs) do
              {:ok, %{type: :directory}} ->
                walk_repository_files(abs, rel)

              {:ok, %{type: :symbolic_link}} ->
                []

              _ ->
                [rel]
            end
          end
        end)

      {:error, _} ->
        []
    end
  end

  defp matching_files(rule, files) do
    globs = Map.get(rule, :applies_to, [])
    allow_prefixes = Map.get(rule, :path_allow_prefixes, [])
    exception = Map.get(rule, :exception)

    files
    |> Enum.filter(fn rel -> Enum.any?(globs, fn g -> glob_matches?(g, rel) end) end)
    |> Enum.reject(fn rel ->
      Enum.any?(allow_prefixes, &String.contains?(rel, &1)) or
        (is_binary(exception) and String.contains?(rel, exception))
    end)
  end

  defp scan_one_file(rule, repo_path, rel) do
    abs = Path.join(repo_path, rel)

    case File.read(abs) do
      {:ok, content} ->
        negative? = Map.get(rule, :negative, false)
        matching_content = content_for_matching(rule, content)
        matched? = Regex.match?(rule.pattern, matching_content)

        cond do
          # Negative rules: fire when pattern is ABSENT
          negative? and not matched? ->
            [
              %{
                rule: rule.id,
                severity: Map.get(rule, :severity, "medium"),
                reason: rule.reason,
                file: rel,
                line: 1,
                match: "(absent)"
              }
            ]

          negative? ->
            []

          matched? ->
            line_findings(rule, rel, content, matching_content)

          true ->
            []
        end

      {:error, _} ->
        []
    end
  end

  defp line_findings(rule, rel, content, matching_content) do
    lines = String.split(content, "\n")
    matching_lines = String.split(matching_content, "\n")
    executable = yaml_executable_lines(rule, rel, matching_lines)

    Enum.zip(lines, matching_lines)
    |> Enum.with_index(1)
    |> Enum.flat_map(fn {{line, matching_line}, n} ->
      cond do
        executable != nil and not MapSet.member?(executable, n) ->
          []

        not Regex.match?(rule.pattern, mask_quoted_args(rule, matching_line)) ->
          []

        # C4: a rule may opt out of matching inside comments. Default false,
        # so no existing rule changes behaviour. Checked BEFORE the pragma
        # test because a commented-out line needs no `hypatia:ignore`.
        Map.get(rule, :skip_comment_lines, false) and comment_line?(line) ->
          []

        # A rule may name a line shape that is its own remediation
        # (e.g. hardcoded_tmp and `mktemp`). Default nil: no rule changes.
        skip_line_match?(rule, line) ->
          []

        ignored?(rule.id, lines, n) ->
          []

        true ->
          [
            %{
              rule: rule.id,
              severity: Map.get(rule, :severity, "medium"),
              reason: rule.reason,
              file: rel,
              line: n,
              match: String.trim(line)
            }
          ]
      end
    end)
  end

  # Line numbers (1-based) of a YAML file that carry executable shell for
  # a `yaml_executable_only` rule: `run:`/`command:` scalar values (block
  # or flow style, quoted keys included) and the content lines of a
  # `run:` block scalar. nil when the rule does not opt in or the file is
  # not YAML, meaning every line is eligible as before.
  defp yaml_executable_lines(rule, rel, lines) do
    if Map.get(rule, :yaml_executable_only, false) and
         (String.ends_with?(rel, ".yml") or String.ends_with?(rel, ".yaml")) do
      {executable, _block} =
        lines
        |> Enum.with_index(1)
        |> Enum.reduce({MapSet.new(), nil}, fn {line, n}, {acc, block_indent} ->
          indent = line_indent(line)
          trimmed = String.trim(line)

          cond do
            block_indent != nil and (trimmed == "" or indent > block_indent) ->
              {MapSet.put(acc, n), block_indent}

            true ->
              case executable_key(line) do
                {:block, key_indent} -> {acc, key_indent}
                :scalar -> {MapSet.put(acc, n), nil}
                :none -> {acc, nil}
              end
          end
        end)

      executable
    end
  end

  defp line_indent(line) do
    case Regex.run(~r/^ */, line) do
      [spaces] -> String.length(spaces)
      _ -> 0
    end
  end

  # Classify a YAML line: a `run:`/`command:` key opening a block scalar,
  # one carrying a scalar value on the same line, or neither. The key may
  # sit after a sequence dash or inside a flow mapping, and may be quoted
  # (`.github/copilot/coding-agent.yml` is JSON-shaped KYAML).
  defp executable_key(line) do
    case Regex.run(~r/^(\s*(?:-\s+)?|[{,]\s*)"?(?:run|command)"?\s*:\s*(.*)$/, line) do
      [_, prefix, value] ->
        value = String.trim(value)

        cond do
          Regex.match?(~r/^[|>][+-]?\s*(#.*)?$/, value) ->
            {:block, String.length(prefix)}

          value == "" ->
            :none

          true ->
            :scalar
        end

      _ ->
        :none
    end
  end

  defp skip_line_match?(%{skip_if_line_matches: %Regex{} = re}, line), do: Regex.match?(re, line)
  defp skip_line_match?(_rule, _line), do: false

  # Blank the quoted arguments of the rule's named commands, repeating until
  # stable so every quoted argument of `grep -e "a" -e "b"` is masked. Only
  # the quoted text goes; separators and later commands are kept intact.
  defp mask_quoted_args(%{mask_quoted_args_of: [_ | _] = cmds}, line) do
    alt = Enum.map_join(cmds, "|", &Regex.escape/1)
    re = Regex.compile!("(\\b(?:#{alt})\\b[^;&|\"']*)([\"'])[^\"']+\\2")
    mask_until_stable(re, line)
  end

  defp mask_quoted_args(_rule, line), do: line

  defp mask_until_stable(re, line) do
    masked = Regex.replace(re, line, "\\1\\2\\2")
    if masked == line, do: line, else: mask_until_stable(re, masked)
  end

  defp content_for_matching(rule, content) do
    if Map.get(rule, :strip_yaml_comments, false) do
      content
      |> String.split("\n")
      |> Enum.map_join("\n", &strip_yaml_comment/1)
    else
      content
    end
  end

  defp strip_yaml_comment(line) do
    line
    |> String.graphemes()
    |> do_strip_yaml_comment(nil, false, nil, [])
    |> Enum.reverse()
    |> Enum.join()
  end

  defp do_strip_yaml_comment([], _quote, _escaped, _previous, acc), do: acc

  defp do_strip_yaml_comment(["#" | _rest], nil, false, previous, acc)
       when previous in [nil, " ", "\t"],
       do: acc

  defp do_strip_yaml_comment([char | rest], quote, escaped, _previous, acc) do
    {next_quote, next_escaped} =
      case {quote, escaped, char} do
        {"\"", true, _} -> {"\"", false}
        {"\"", false, "\\"} -> {"\"", true}
        {"\"", false, "\""} -> {nil, false}
        {"'", false, "'"} -> {nil, false}
        {nil, false, "\""} -> {"\"", false}
        {nil, false, "'"} -> {"'", false}
        _ -> {quote, false}
      end

    do_strip_yaml_comment(rest, next_quote, next_escaped, char, [char | acc])
  end

  # Inline pragma: this line OR the previous line carries
  # `hypatia:ignore <rule_id>` (in any comment syntax we recognise), or the
  # estate-wide `hypatia: allow <module>/<rule_id>` directive. Before this was
  # wired, `hypatia: allow` was silently inert here although CLAUDE.md teaches
  # it as the second rung of the suppression ladder. Both module spellings are
  # accepted: the findings are EMITTED as `content_patterns` (cli.ex) but the
  # rule lives in this module, so an author can reasonably write either.
  #
  # Rule ids are ATOMS (`:hardcoded_tmp`): the needle hides that through
  # interpolation, but `inline_allowed?/4` compares strings, so stringify.
  #
  # `n == 1` has no previous line: `Enum.at(lines, -1)` would wrap to the LAST
  # line, letting a trailing pragma suppress a hit on line 1.
  defp ignored?(rule_id, lines, n) do
    here = Enum.at(lines, n - 1, "")
    prev = if n > 1, do: Enum.at(lines, n - 2, ""), else: ""
    needle = "hypatia:ignore #{rule_id}"

    String.contains?(here, needle) or String.contains?(prev, needle) or
      Enum.any?(
        ["content_patterns", "cicd_rules"],
        &Hypatia.ScannerSuppression.inline_allowed?(here, prev, &1, to_string(rule_id))
      )
  end

  # C4 helper: is this line ENTIRELY a comment? Deliberately conservative for
  # general content rules. YAML rules can opt into the quote-aware trailing
  # comment handling above. Covers `#` (YAML/shell/Elixir) and `//`
  # (JS/Rust/C). `--` is a long-option prefix in workflow command lines.
  defp comment_line?(line) do
    t = String.trim_leading(line)

    String.starts_with?(t, "#") or String.starts_with?(t, "//")
  end

  defp glob_matches?(glob, path) do
    # Support: "*.ext" (suffix), "**/path/**", literal "Justfile" / "Mustfile",
    # "*/segment/*" (substring).
    cond do
      String.starts_with?(glob, "*.") ->
        String.ends_with?(path, String.replace_leading(glob, "*", ""))

      not String.contains?(glob, "*") ->
        String.ends_with?(path, glob) or path == glob

      true ->
        # Convert glob to regex: ** → .*, * → [^/]*
        re =
          glob
          |> Regex.escape()
          |> String.replace("\\*\\*", ".*")
          |> String.replace("\\*", "[^/]*")
          |> then(&Regex.compile!("^#{&1}$"))

        Regex.match?(re, path)
    end
  end

  # ---------------------------------------------------------------------------
  # Duplicate cron schedules (#362)
  # ---------------------------------------------------------------------------
  #
  # A workflow whose `on.schedule` lists multiple `cron:` entries that fire on
  # the same day-of-week is usually a consolidation artefact (merged-in source
  # workflows each carrying their own trigger): wasted runner minutes and log
  # noise. Two shapes are flagged:
  #
  #   1. >= 2 entries sharing the same day-of-week field (e.g. three `* * 1`
  #      Monday crons inherited from pre-consolidation workflows).
  #   2. A daily entry (`* * *`) and a day-specific entry at the same HH:MM —
  #      the specific entry is a strict subset of the daily one.
  #
  # Root-fixed estate-wide in hypatia#331 (tests.yml, verify-proofs.yml).
  # Distinct intentional triggers (different HH:MM, or different `if:` gates on
  # the same day) are advisory under shape (1) and never auto-removed.

  @doc """
  Scan `repo_path`'s workflow files for redundant `cron:` schedules (#362).

  Reads each `.github/workflows/*.{yml,yaml}` (root or nested monorepo copy)
  and returns the findings from `check_duplicate_cron_schedules/2` for each.

  Returns `[%{rule:, severity:, file:, reason:, fix:, crons:}]`.
  """
  def scan_duplicate_cron_schedules(repo_path) do
    Hypatia.Walk.wildcard("#{repo_path}/**/*", match_dot: true)
    |> Enum.reject(fn path ->
      case File.lstat(path) do
        {:ok, %{type: :directory}} -> true
        {:ok, %{type: :symbolic_link}} -> true
        _ -> false
      end
    end)
    |> Enum.map(&Path.relative_to(&1, repo_path))
    |> Enum.filter(&workflow_file?/1)
    |> Enum.flat_map(fn rel ->
      case File.read(Path.join(repo_path, rel)) do
        {:ok, content} -> check_duplicate_cron_schedules(rel, content)
        {:error, _} -> []
      end
    end)
  end

  @doc """
  Pure predicate behind `scan_duplicate_cron_schedules/1`: parse the `cron:`
  list entries in workflow `content` and return findings for `path`. Lines
  that are not 5-field cron expressions (and commented-out `# - cron:` lines)
  are ignored.
  """
  def check_duplicate_cron_schedules(path, content) do
    crons = parse_cron_entries(content)

    same_dow =
      crons
      |> Enum.group_by(& &1.dow)
      |> Enum.filter(fn {_dow, list} -> length(list) >= 2 end)
      |> Enum.map(fn {dow, list} ->
        raws = Enum.map(list, & &1.raw)

        %{
          rule: :duplicate_cron_schedule,
          severity: :medium,
          file: path,
          reason:
            "#{length(list)} cron entries fire on the same day-of-week (#{dow_label(dow)}): #{Enum.join(raws, ", ")} — likely a consolidation artefact.",
          fix:
            "Collapse to a single cron unless the triggers serve distinct purposes (e.g. different `if:` gates); otherwise drop the redundant entries.",
          crons: raws
        }
      end)

    daily = Enum.filter(crons, &(&1.dow == "*"))
    specific = Enum.reject(crons, &(&1.dow == "*"))

    subsets =
      for d <- daily, s <- specific, d.min == s.min and d.hour == s.hour do
        %{
          rule: :duplicate_cron_schedule,
          severity: :medium,
          file: path,
          reason:
            "cron `#{s.raw}` is a strict subset of the daily cron `#{d.raw}` (same HH:MM); the daily trigger already covers that day.",
          fix:
            "Drop the day-specific entry `#{s.raw}` — the daily `#{d.raw}` already runs at that time.",
          crons: [d.raw, s.raw]
        }
      end

    same_dow ++ subsets
  end

  defp workflow_file?(rel) do
    String.contains?(rel, ".github/workflows/") and
      (String.ends_with?(rel, ".yml") or String.ends_with?(rel, ".yaml"))
  end

  defp parse_cron_entries(content) do
    ~r/^\s*-\s*cron:\s*["']?([\d*,\/\- ]+?)["']?\s*(?:#[^\n]*)?$/m
    |> Regex.scan(content)
    |> Enum.map(fn [_, expr] -> String.trim(expr) end)
    |> Enum.map(&parse_one_cron/1)
    |> Enum.reject(&is_nil/1)
  end

  defp parse_one_cron(expr) do
    case String.split(expr, " ", trim: true) do
      [min, hour, _dom, _mon, dow] -> %{raw: expr, min: min, hour: hour, dow: dow}
      _ -> nil
    end
  end

  defp dow_label("*"), do: "every day"
  defp dow_label(dow), do: "day-of-week #{dow}"

  # ---------------------------------------------------------------------------
  # CI/CD Waste Detection
  # ---------------------------------------------------------------------------

  @waste_patterns [
    %{
      id: :duplicate_workflow,
      severity: :medium,
      auto_fixable: true,
      description: "Multiple workflows doing same thing"
    },
    %{
      id: :unused_publish_workflows,
      severity: :low,
      auto_fixable: true,
      description: "5+ platform-specific publish workflows"
    },
    %{
      id: :mirror_missing_secrets,
      severity: :medium,
      auto_fixable: true,
      description: "mirror.yml exists but no GITLAB_SSH_KEY/BITBUCKET_SSH_KEY"
    },
    %{
      id: :npm_in_workflow,
      severity: :high,
      auto_fixable: true,
      description:
        "npm install/npx in a workflow where the JS runtime order allows Bun, Deno or pnpm"
    },
    %{
      id: :spec_repo_full_ci,
      severity: :medium,
      auto_fixable: true,
      description: "Spec-only repo with 10+ workflows"
    },
    %{
      id: :semgrep_language_mismatch,
      severity: :medium,
      auto_fixable: true,
      description: "semgrep.yml in repos without Python/Go/JS"
    },
    %{
      id: :excessive_workflow_count,
      severity: :low,
      auto_fixable: false,
      description: "More than 15 workflows -- consolidate"
    },
    %{
      id: :missing_directory_workflow,
      severity: :low,
      auto_fixable: true,
      description: "zig-ffi.yml workflow but no zig/ directory"
    },

    # Workflow hygiene: irrelevant template workflows
    %{
      id: :irrelevant_ts_blocker,
      severity: :low,
      auto_fixable: true,
      description: "ts-blocker.yml in repo with no TypeScript or JavaScript"
    },
    %{
      id: :irrelevant_npm_blocker,
      severity: :low,
      auto_fixable: true,
      description: "npm-bun-blocker.yml in repo with no JS package ecosystem"
    },
    %{
      id: :irrelevant_jekyll,
      severity: :medium,
      auto_fixable: true,
      description:
        "Jekyll workflow in repo with no _config.yml or Gemfile (estate policy bans Jekyll; replacement is casket-ssg)"
    },
    %{
      id: :irrelevant_guix_nix,
      severity: :low,
      auto_fixable: true,
      description: "guix-nix-policy.yml in repo with no Guix or Nix configuration"
    },
    %{
      id: :irrelevant_wellknown,
      severity: :low,
      auto_fixable: true,
      description: "wellknown-enforcement.yml in repo with no .well-known/ directory"
    },
    %{
      id: :irrelevant_rsr_antipattern,
      severity: :low,
      auto_fixable: true,
      description: "rsr-antipattern.yml in repo without RSR markers"
    },
    %{
      id: :redundant_scorecard_enforcer,
      severity: :low,
      auto_fixable: true,
      description: "scorecard-enforcer.yml redundant with scorecard.yml"
    },
    %{
      id: :redundant_instant_sync,
      severity: :low,
      auto_fixable: true,
      description: "instant-sync.yml redundant with mirror.yml"
    },
    %{
      id: :redundant_security_policy_wf,
      severity: :info,
      auto_fixable: true,
      description: "security-policy.yml checking for SECURITY.md that already exists"
    },

    # Standalone workflows subsumed by governance-reusable.yml (per the
    # hyperpolymath/standards governance-reusable.yml header). When
    # `governance.yml` is present in a repo, every name in
    # @subsumed_standalones below is redundant — its logic runs via the
    # reusable and the standalone copy drifts independently.
    %{
      id: :redundant_subsumed_standalone,
      severity: :medium,
      auto_fixable: true,
      description:
        "Standalone workflow whose logic is already exercised by governance.yml (calls governance-reusable.yml)"
    },

    # rust-ci.yml exists but the repo has no Cargo.toml at root and no .rs
    # files anywhere — guaranteed install/build failure. Cousin of
    # :missing_rust_ci, which catches the inverse (Cargo.toml without CI).
    %{
      id: :irrelevant_rust_ci,
      severity: :high,
      auto_fixable: true,
      description:
        "rust-ci.yml in repo with no Cargo.toml at root and no .rs files (guaranteed install failure)"
    },

    # Missing language-appropriate CI
    %{
      id: :missing_julia_ci,
      severity: :high,
      auto_fixable: true,
      description: "Julia package without CI running Pkg.test()"
    },
    %{
      id: :missing_rust_ci,
      severity: :high,
      auto_fixable: true,
      description: "Rust crate without CI running cargo test"
    },
    %{
      id: :missing_elixir_ci,
      severity: :medium,
      auto_fixable: true,
      description: "Elixir project without CI running mix test"
    },
    %{
      id: :missing_zig_ci,
      severity: :medium,
      auto_fixable: true,
      description: "Zig project without CI running zig build test"
    },

    # --- Rules derived from 2026-03-18 session: Maximize Value ---
    %{
      id: :missing_github_actions_dependabot,
      severity: :medium,
      auto_fixable: true,
      description: "Dependabot missing github-actions ecosystem"
    },
    %{
      id: :missing_workflow_caching,
      severity: :low,
      auto_fixable: true,
      description:
        "Setup action missing built-in caching (setup-node, setup-python, setup-zig, etc.)"
    }
  ]

  def waste_patterns, do: @waste_patterns

  def detect_waste(repo_info) do
    workflows = Map.get(repo_info, :workflows, [])
    dirs = Map.get(repo_info, :directories, [])

    results = []

    results =
      if length(workflows) > 15 do
        [%{pattern: :excessive_workflow_count, count: length(workflows)} | results]
      else
        results
      end

    results =
      if "zig-ffi.yml" in workflows and "zig/" not in dirs and "ffi/zig/" not in dirs do
        [%{pattern: :missing_directory_workflow, workflow: "zig-ffi.yml"} | results]
      else
        results
      end

    results =
      if "mirror.yml" in workflows do
        secrets = Map.get(repo_info, :secrets, [])

        if "GITLAB_SSH_KEY" not in secrets and "BITBUCKET_SSH_KEY" not in secrets do
          [%{pattern: :mirror_missing_secrets} | results]
        else
          results
        end
      else
        results
      end

    # Workflow hygiene: detect irrelevant workflows based on repo tech stack
    languages = Map.get(repo_info, :languages, [])
    files = Map.get(repo_info, :files, [])

    irrelevant_checks = [
      {:irrelevant_ts_blocker, "ts-blocker.yml",
       fn -> "typescript" not in languages and "javascript" not in languages end},
      {:irrelevant_npm_blocker, "npm-bun-blocker.yml",
       fn -> "package.json" not in files and "package-lock.json" not in files end},
      {:irrelevant_jekyll, "jekyll.yml",
       fn -> "_config.yml" not in files and "Gemfile" not in files end},
      {:irrelevant_jekyll, "jekyll-gh-pages.yml",
       fn -> "_config.yml" not in files and "Gemfile" not in files end},
      {:irrelevant_guix_nix, "guix-nix-policy.yml",
       fn -> "flake.nix" not in files and "manifest.scm" not in files end},
      {:irrelevant_wellknown, "wellknown-enforcement.yml", fn -> ".well-known" not in dirs end},
      {:redundant_scorecard_enforcer, "scorecard-enforcer.yml",
       fn -> "scorecard.yml" in workflows end},
      {:redundant_instant_sync, "instant-sync.yml", fn -> "mirror.yml" in workflows end}
    ]

    results =
      Enum.reduce(irrelevant_checks, results, fn {pattern, wf, check_fn}, acc ->
        if wf in workflows and check_fn.() do
          [%{pattern: pattern, workflow: wf, auto_fixable: true} | acc]
        else
          acc
        end
      end)

    # Subsumed standalones: when `governance.yml` is present in the repo,
    # each of these standalone workflow files is redundant — its logic
    # already runs via the standards governance-reusable.yml. Authoritative
    # list per the reusable's own header comment in hyperpolymath/standards.
    subsumed_standalones = [
      "workflow-linter.yml",
      "language-policy.yml",
      "quality.yml",
      "security-policy.yml",
      "guix-nix-policy.yml",
      "npm-bun-blocker.yml",
      "ts-blocker.yml",
      "rsr-antipattern.yml",
      "wellknown-enforcement.yml"
    ]

    results =
      if "governance.yml" in workflows do
        Enum.reduce(subsumed_standalones, results, fn wf, acc ->
          if wf in workflows do
            [%{pattern: :redundant_subsumed_standalone, workflow: wf, auto_fixable: true} | acc]
          else
            acc
          end
        end)
      else
        results
      end

    # rust-ci.yml without any Rust code in the repo. Mirrors
    # :missing_rust_ci (which detects the inverse) but uses the same
    # file-presence and *.rs walk heuristics that BaselineHealth uses.
    has_rs_anywhere =
      Map.get(repo_info, :rs_file_count, 0) > 0 or
        Enum.any?(files, &String.ends_with?(&1, ".rs"))

    results =
      if "rust-ci.yml" in workflows and "Cargo.toml" not in files and not has_rs_anywhere do
        [%{pattern: :irrelevant_rust_ci, workflow: "rust-ci.yml", auto_fixable: true} | results]
      else
        results
      end

    # Missing language-appropriate CI
    has_ci = Enum.any?(workflows, fn w -> w in ["ci.yml", "CI.yml", "test.yml"] end)

    results =
      if "Project.toml" in files and not has_ci do
        [%{pattern: :missing_julia_ci, auto_fixable: true} | results]
      else
        results
      end

    results =
      if "Cargo.toml" in files and not has_ci and "rust.yml" not in workflows and
           "build.yml" not in workflows do
        [%{pattern: :missing_rust_ci, auto_fixable: true} | results]
      else
        results
      end

    results =
      if "mix.exs" in files and not has_ci and
           "elixir.yml" not in workflows and "mix.yml" not in workflows and
           "beam.yml" not in workflows and "elixir-ci.yml" not in workflows do
        [%{pattern: :missing_elixir_ci, auto_fixable: true} | results]
      else
        results
      end

    results
  end

  # ---------------------------------------------------------------------------
  # License Validation
  # ---------------------------------------------------------------------------
  #
  # POLICY — Manual Only (owner directive 2026-06-02; triggered by neurophone#99)
  # ----------------------------------------------------------------------------
  # Findings emitted by this section are **report-only** (flag for a person).
  # They MUST NEVER reach `:auto_execute` confidence, regardless of how
  # cleanly the SPDX validator fires. Licence / SPDX remediation is
  # manual, per-file, owner-only. Every prior LLM-driven sweep has
  # scrambled headers, mis-licensed third-party code, or reverted owner
  # decisions (see neurophone#99 closed 2026-06-02).
  #
  # Five-way classification (verbatim owner directive 2026-06-02):
  #   "mpl-2.0 is for my sole repos, all rights reserved is for 007,
  #    agpl-3.0-or-later is for those shared with my son, and leave other
  #    people's forked stuff alone … only palimpsest license for obvious
  #    reasons should be talking about palipsest and palimpsest plasma,
  #    and consent-aware-http, but in that case prospectively"
  #
  #   1. Sole owner repos (default) → MPL-2.0
  #   2. The 007 repo               → All Rights Reserved (out-of-scope)
  #   3. Shared with son            → AGPL-3.0-or-later (idaptik, paint-type, …)
  #   4. Third-party / forks        → leave alone, flag-only
  #   5. Palimpsest carve-out       → PMPL-1.0-or-later for EXACTLY
  #                                    palimpsest-license, palimpsest-plasma,
  #                                    and consent-aware-http (prospective)
  #
  # Canonical memory files:
  #   ~/.claude/projects/.../feedback_estate_license_policy_umbrella.md
  #   ~/.claude/projects/.../feedback_no_automated_licence_edits.md
  #
  # Downstream consumers (recipe-generator, dispatch-runner) MUST treat
  # any licence-category finding as `auto_fixable: false` / strategy
  # `:report_only`. The `license_finding_severity_cap/1` and
  # `license_finding_strategy/0` functions below encode that cap.
  # `license_related_finding?/1` and `license_finding_strategy/0` are
  # called by `Hypatia.TriangleRouter` (the routing choke point) and
  # `license_related_finding?/1` by `Hypatia.RecipeGenerator.generate_recipe/2`.
  # `license_finding_severity_cap/1` has no caller yet: no severity is
  # capped by it.
  # ----------------------------------------------------------------------------

  @required_spdx "MPL-2.0"
  # `MPL-2.0` is intentionally absent here — it's the required identifier
  # (the first/second clauses of validate_license/2 short-circuit before
  # this list is consulted). MPL-1.0 / MPL-1.0-or-later are the only
  # legacy MPL identifiers seen in estate history; both must rewrite to
  # MPL-2.0 (org policy refresh 2026-05-25, applies to docs AND code).
  #
  # PMPL-1.0 / PMPL-1.0-or-later (Palimpsest MPL) added 2026-05-28 after a
  # standards sweep found 25 reusable workflow files still carrying the
  # legacy PMPL header (standards#249). Same migration target: MPL-2.0.
  @wrong_licenses [
    "MIT",
    "Apache-2.0",
    "MPL-1.0",
    "MPL-1.0-or-later",
    "PMPL-1.0",
    "PMPL-1.0-or-later",
    "AGPL-3.0",
    "GPL-3.0"
  ]

  # Repos that legitimately use AGPL-3.0-or-later (co-developed with family, etc.)
  @agpl_exception_repos ["game-server-admin", "idaptik", "airborne-submarine-squadron"]

  # Repos that legitimately use PMPL-1.0-or-later (Palimpsest MPL).
  # paint-type (JoshuaJewell/son's repo) uses PMPL-1.0-or-later for source/doc
  # SPDX headers with MPL-2.0 only as the LICENSE-file fallback (explicit dual
  # pattern, paint-type#4 owner carve-out 2026-06-01). Estate-licence-debt
  # audits flagging this as a mismatch are FALSE POSITIVES.
  @pmpl_exception_repos ["paint-type"]

  # Per-repo path globs to skip strict SPDX-vs-LICENSE checking on.
  # echidna intentionally keeps doc files at MPL-2.0 even though the LICENSE
  # file is AGPL (owner reverted PR #149 docs reconciliation 2026-05-30 —
  # this is owner-managed and must NOT be auto-reconciled by sweep rules).
  @license_exception_paths %{
    "echidna" => [
      "docs/**",
      "EXPLAINME.adoc",
      "CLAUDE.md",
      "../../.github/CONTRIBUTING.md",
      "FAQ.md"
    ]
  }

  def required_spdx, do: @required_spdx
  def agpl_exception_repos, do: @agpl_exception_repos
  def pmpl_exception_repos, do: @pmpl_exception_repos
  def license_exception_paths, do: @license_exception_paths

  @doc """
  Return the list of path globs that are exempt from strict SPDX-vs-LICENSE
  checking for the given repo. Returns `[]` if the repo has no carve-out.
  """
  def license_exception_paths_for(repo_name) when is_binary(repo_name) do
    Map.get(@license_exception_paths, repo_name, [])
  end

  def license_exception_paths_for(_), do: []

  # ---------------------------------------------------------------------------
  # License-finding strategy cap (owner directive 2026-06-02)
  # ---------------------------------------------------------------------------
  #
  # License/SPDX findings MUST NEVER drive auto-execute fixes. These helpers
  # are the canonical cap. Hypatia.TriangleRouter applies the strategy cap at
  # the routing choke point (ownership_cap/1,2, so recipe_strategy/2,
  # action_strategy/2, the dispatch manifest and FleetDispatcher all see it),
  # and Hypatia.RecipeGenerator never marks a licence category auto_fixable.
  # Do not bypass.

  @doc """
  Strategy for any licence-related finding. Always `:report_only`: flagged
  for a person, never `:auto_execute` and never `:review` (the review tier
  lets rhodibot open a PR, and a bot-opened licence PR is what neurophone#99
  was). Owner must approve and apply licence edits manually.

  This matches `.machine_readable/fix-ownership-policy.json`, whose
  `flag_only` group routes every shipped licence recipe to `:report_only`.
  """
  def license_finding_strategy, do: :report_only

  @doc """
  Maximum severity any licence-related finding may carry. Capped at `:warn`
  so the dispatcher never escalates to auto-execute confidence.
  """
  def license_finding_severity_cap(_severity), do: :warn

  @doc """
  Returns true if a finding category / recipe / pattern id is licence-related
  and therefore subject to the auto-fix refusal gate. Both spellings count:
  "license" and the British "licence" (the estate writes "licence"), as do
  SPDX, PMPL, MPL-2, AGPL and Palimpsest, in any case. Its counterpart is the
  refusal gate in `gitbot-fleet/scripts/dispatch-runner.sh`; nothing in this
  repository checks that the two match the same words.
  """
  def license_related_finding?(category_or_recipe) when is_binary(category_or_recipe) do
    lower = String.downcase(category_or_recipe)

    String.contains?(lower, "license") or
      String.contains?(lower, "licence") or
      String.contains?(lower, "spdx") or
      String.contains?(lower, "pmpl") or
      String.contains?(lower, "mpl-2") or
      String.contains?(lower, "agpl") or
      String.contains?(lower, "palimpsest")
  end

  def license_related_finding?(_), do: false

  @doc """
  Five-way licence classification per owner directive 2026-06-02. Returned
  as a map for downstream tooling that needs to render policy in error
  messages or PR descriptions.
  """
  def owner_license_classification do
    %{
      sole_owner_repos: "MPL-2.0",
      "007": "All Rights Reserved",
      shared_with_son: "AGPL-3.0-or-later",
      third_party_forks: :leave_alone,
      palimpsest_carve_out: %{
        license: "PMPL-1.0-or-later",
        repos: ["palimpsest-license", "palimpsest-plasma", "consent-aware-http"],
        note: "consent-aware-http is prospective only — do NOT retroactively flip"
      }
    }
  end

  @doc """
  Validate a license SPDX identifier, optionally scoped to a repo name.
  AGPL-3.0-or-later is permitted for repos in @agpl_exception_repos.
  PMPL-1.0 / PMPL-1.0-or-later is permitted for repos in @pmpl_exception_repos.
  """
  def validate_license(spdx_id, repo_name \\ nil)

  def validate_license(spdx_id, repo_name) do
    cond do
      double_suffix?(spdx_id) ->
        {:error, :spdx_double_suffix, spdx_id}

      spdx_id == @required_spdx ->
        :ok

      spdx_id == "MPL-2.0" ->
        :ok_fallback

      spdx_id in ["AGPL-3.0", "AGPL-3.0-or-later"] and repo_name in @agpl_exception_repos ->
        :ok_agpl_exception

      spdx_id in ["PMPL-1.0", "PMPL-1.0-or-later"] and repo_name in @pmpl_exception_repos ->
        :ok_pmpl_exception

      spdx_id in @wrong_licenses ->
        {:error, :wrong_license, spdx_id}

      true ->
        {:warning, :unknown_license, spdx_id}
    end
  end

  @doc """
  Validate a license SPDX identifier for a specific file path within a repo.
  If the file path matches a glob in @license_exception_paths for the repo,
  returns `:ok_path_exception` regardless of the SPDX identifier — used by
  doc-vs-source carve-outs (e.g. echidna's MPL-2.0 docs under AGPL LICENSE).
  """
  def validate_license(spdx_id, repo_name, file_path)
      when is_binary(repo_name) and is_binary(file_path) do
    globs = license_exception_paths_for(repo_name)

    if Enum.any?(globs, &path_matches_glob?(file_path, &1)) do
      :ok_path_exception
    else
      validate_license(spdx_id, repo_name)
    end
  end

  # Minimal glob match: `**` (any depth), `*` (no slash), literal otherwise.
  defp path_matches_glob?(path, glob) do
    regex_src =
      glob
      |> String.replace(".", "\\.")
      |> String.replace("**", "::DOUBLESTAR::")
      |> String.replace("*", "[^/]*")
      |> String.replace("::DOUBLESTAR::", ".*")

    Regex.match?(~r/\A#{regex_src}\z/, path)
  end

  # Detect SPDX identifiers with a duplicated `-or-later` (or `+`) suffix —
  # the rhodibot regex-regression class observed 2026-05-27 in
  # the-nash-equilibrium#41. The deployed bot's auto-fix applies
  # `s/AGPL-3.0/AGPL-3.0-or-later/` without a word-boundary anchor, so
  # files that already carry `-or-later` end up with the suffix duplicated.
  # A canonical SPDX identifier never repeats its `-or-later` clause and
  # the `+` short-form is mutually exclusive with `-or-later` (so
  # `…-or-later+` and `…+-or-later` are also malformed). Returns true for
  # malformed strings; validate_license/2 maps that to
  # `{:error, :spdx_double_suffix, …}` (ERR-LIC-001 in the catalog).
  defp double_suffix?(spdx_id) when is_binary(spdx_id) do
    String.contains?(spdx_id, "-or-later-or-later") or
      String.contains?(spdx_id, "-or-later+") or
      Regex.match?(~r/\+-or-later\b/, spdx_id)
  end

  defp double_suffix?(_), do: false

  # ---------------------------------------------------------------------------
  # Error Catalog IDs
  # ---------------------------------------------------------------------------

  @error_catalog %{
    "ERR-WF-001" => %{
      type: :unpinned_action,
      severity: :high,
      detection: [:workflow_linter, :grep_pattern],
      prevention: [:pre_commit_hook, :ci_check, :code_review]
    },
    "ERR-WF-002" => %{
      type: :missing_permissions,
      severity: :high,
      detection: [:workflow_linter, :grep_pattern],
      prevention: [:pre_commit_hook, :ci_check, :template]
    },
    "ERR-WF-003" => %{
      type: :missing_spdx,
      severity: :medium,
      detection: [:grep_pattern],
      prevention: [:pre_commit_hook, :template]
    },
    "ERR-LIC-001" => %{
      type: :spdx_double_suffix,
      severity: :high,
      detection: [:grep_pattern, :validate_license],
      prevention: [:pre_commit_hook, :rhodibot_regex_word_boundary]
    },
    "ERR-WF-004" => %{
      type: :codeql_mismatch,
      severity: :medium,
      detection: [:workflow_run_failure, :manual_review],
      prevention: [:language_detection_hook, :ci_check]
    },
    "ERR-WF-005" => %{
      type: :duplicate_workflow,
      severity: :low,
      detection: [:manual_review, :file_comparison],
      prevention: [:template_standardization]
    },
    "ERR-WF-006" => %{
      type: :undefined_secret,
      severity: :high,
      detection: [:workflow_run_failure],
      prevention: [:secret_validation_hook, :conditional_guards]
    },
    "ERR-WF-007" => %{
      type: :empty_workflow,
      severity: :low,
      detection: [:file_size_check],
      prevention: [:template_cleanup]
    },
    "ERR-WF-008" => %{
      type: :irrelevant_workflow,
      severity: :low,
      detection: [:workflow_hygiene_scan, :language_detection],
      prevention: [:template_customization, :hypatia_scan]
    },
    "ERR-WF-009" => %{
      type: :redundant_workflow,
      severity: :low,
      detection: [:workflow_hygiene_scan],
      prevention: [:template_customization]
    },
    "ERR-WF-010" => %{
      type: :missing_language_ci,
      severity: :high,
      detection: [:workflow_hygiene_scan, :language_detection],
      prevention: [:template_ci_generation, :hypatia_scan]
    },
    "ERR-DEP-001" => %{
      type: :vulnerable_dependency,
      severity: :critical,
      detection: [:dependabot, :trivy_scan],
      prevention: [:dependabot_auto_update, :renovate, :lockfile]
    },
    "ERR-SEC-001" => %{
      type: :missing_branch_protection,
      severity: :high,
      detection: [:scorecard, :gh_api_check],
      prevention: [:ruleset, :branch_protection_api]
    },
    "ERR-SEC-002" => %{
      type: :missing_security_md,
      severity: :medium,
      detection: [:file_existence_check],
      prevention: [:template]
    },
    "ERR-WF-011" => %{
      type: :missing_github_actions_dependabot,
      severity: :medium,
      detection: [:file_existence_check, :content_scan],
      prevention: [:template]
    },
    "ERR-WF-012" => %{
      type: :missing_workflow_caching,
      severity: :low,
      detection: [:workflow_audit, :content_scan],
      prevention: [:template]
    },
    "ERR-WF-013" => %{
      type: :missing_timeout_minutes,
      severity: :medium,
      detection: [:workflow_audit, :content_scan],
      prevention: [:template, :pre_commit_hook]
    },
    "ERR-GIT-001" => %{
      type: :crlf_blob_without_gitattributes,
      severity: :medium,
      detection: [:git_state, :content_scan],
      prevention: [:gitattributes_template]
    },
    "ERR-PR-001" => %{
      type: :obsolete_pr_target_sha_stale,
      severity: :info,
      detection: [:gh_api_check, :pr_inventory],
      prevention: [:branch_protection]
    },
    "ERR-WF-014" => %{
      type: :d_burn_double_trigger,
      severity: :medium,
      detection: [:workflow_audit],
      prevention: [:concurrency_cancel, :branch_scope]
    },
    "ERR-SEC-003" => %{
      type: :b_allowlist_missing,
      severity: :high,
      detection: [:gh_api_check],
      prevention: [:actions_permissions_sync]
    }
  }

  def error_catalog, do: @error_catalog
  def error_type(id), do: get_in(@error_catalog, [id, :type])
end
