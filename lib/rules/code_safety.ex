# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.Rules.CodeSafety do
  @moduledoc """
  Primary Elixir rules for code safety.

  Detects dangerous patterns in Rust, ReScript, BEAM, and container code.
  """

  # ---------------------------------------------------------------------------
  # Dangerous Code Patterns (per language)
  # ---------------------------------------------------------------------------

  @rust_patterns [
    %{
      id: :unwrap_without_check,
      severity: :high,
      pattern: ~r/\.unwrap\(\)/,
      cwe: "CWE-754",
      description: "unwrap() without prior check -- DoS via panic"
    },
    %{
      id: :unwrap_dangerous_default,
      severity: :low,
      pattern: ~r/\.unwrap_or\(0\)/,
      cwe: "CWE-252",
      description: "unwrap_or(0) masks errors with 0 default -- no panic; verify 0 is safe"
    },
    %{
      id: :expect_in_hot_path,
      severity: :medium,
      pattern: ~r/\.expect\(/,
      cwe: "CWE-754",
      # A one-time initialiser is not a hot path. Without this the rule fires on
      # `LazyLock::new(|| Regex::new(..).expect(..))`, which compiles exactly once
      # -- measured 2026-07-29: 11 of 28 findings in gitbot-fleet were this shape,
      # and the suggested remediation (cache it) described code that already existed.
      context: :runtime_path,
      description: "expect() in hot path"
    },
    %{
      id: :lock_unwrap,
      severity: :high,
      pattern: ~r/\.lock\(\)\.unwrap\(\)/,
      cwe: "CWE-754",
      description: "Lock.unwrap() without poison handling"
    },
    %{
      id: :rwlock_unwrap,
      severity: :high,
      pattern: ~r/\.(read|write)\(\)\.unwrap\(\)/,
      cwe: "CWE-754",
      description: "RwLock read/write unwrap -- poison will cascade panic"
    },
    %{
      id: :unsafe_block,
      severity: :medium,
      pattern: ~r/unsafe\s*\{/,
      cwe: "CWE-676",
      description: "unsafe block -- requires SAFETY comment"
    },
    %{
      id: :panic_macro,
      severity: :high,
      pattern: ~r/panic!\s*\(/,
      cwe: "CWE-754",
      description: "panic! macro causes unrecoverable crash"
    },
    %{
      id: :todo_macro,
      severity: :high,
      pattern: ~r/todo!\s*\(/,
      cwe: "CWE-754",
      description: "todo! macro marks incomplete implementation that will panic"
    },
    %{
      id: :unimplemented_macro,
      severity: :high,
      pattern: ~r/unimplemented!\s*\(/,
      cwe: "CWE-754",
      description: "unimplemented! macro marks unfinished code that will panic"
    },
    %{
      id: :transmute,
      severity: :critical,
      pattern: ~r/transmute/,
      cwe: "CWE-704",
      description: "mem::transmute bypasses type safety with unchecked bit reinterpretation"
    },
    %{
      id: :mem_forget,
      severity: :high,
      pattern: ~r/mem::forget/,
      cwe: "CWE-401",
      description: "mem::forget leaks memory by skipping Drop"
    },
    %{
      id: :manually_drop,
      severity: :medium,
      pattern: ~r/ManuallyDrop/,
      cwe: "CWE-401",
      description: "ManuallyDrop requires manual resource management, risk of leaks"
    },
    %{
      id: :from_raw,
      severity: :high,
      # Only the constructors that take a raw pointer or handle and are
      # `unsafe`. A bare `from_raw` also matched safe APIs such as
      # `rustix::process::Pid::from_raw(i32)` (gitbot-fleet#673).
      pattern:
        ~r/\b(?:Box|Arc|Rc|Weak|Vec|String|CString|OsString|NonNull|Waker)(?:(?:::)?<(?:[^<>\n]|<(?:[^<>\n]|<[^<>\n]*>)*>)*>)?>?::from_raw\b|\bfrom_raw_(?:parts|parts_mut|fd|handle|socket)\b/,
      cwe: "CWE-676",
      description: "from_raw constructs types from raw pointers without safety checks"
    },
    %{
      id: :as_ptr,
      severity: :medium,
      pattern: ~r/as_ptr/,
      cwe: "CWE-676",
      description: "as_ptr exposes raw pointer that may dangle or alias unsafely"
    }
  ]

  @rescript_patterns [
    %{
      id: :getexn_on_external,
      severity: :critical,
      pattern: ~r/getExn/,
      cwe: "CWE-754",
      description: "getExn on external data -- use pattern matching"
    },
    %{
      id: :obj_magic,
      severity: :high,
      pattern: ~r/Obj\.magic/,
      cwe: "CWE-704",
      description: "Obj.magic bypassing type safety"
    },
    %{
      id: :json_decode_no_validation,
      severity: :critical,
      pattern: ~r/JSON\.parseExn/,
      cwe: "CWE-20",
      description: "JSON decode without validation"
    }
  ]

  # AffineScript hand-port pitfalls — patterns that hand-ports from
  # ReScript/OCaml routinely leak into `.affine` files but that the
  # AffineScript grammar rejects. Both surfaced during the sustainabot
  # ReScript->AffineScript migration (gitbot-fleet#148, 2026-05-26).
  # Cross-references: affinescript repo CLAUDE.md "Hypatia and gitbot-fleet
  # standing rules" + the agent-memory entries
  # `feedback_affinescript_handle_keyword_gotcha.md` /
  # `feedback_affinescript_no_ocaml_float_ops.md`.
  @affine_hand_port_patterns [
    %{
      id: :handle_as_fn_name,
      severity: :high,
      pattern: ~r/(?:^|\n)\s*(?:pub\s+)?(?:total\s+)?fn\s+handle\s*[\(\<]/,
      cwe: "CWE-1109",
      description:
        "Function named `handle` collides with AffineScript HANDLE keyword token (used by `handle body { handlers }` effect-handler expression form). Rename to `dispatch`, `handle_request`, `handle_event`, etc."
    },
    %{
      id: :ocaml_style_float_div,
      severity: :high,
      pattern: ~r/[a-zA-Z0-9_)\]]\s*\/\.\s/,
      cwe: "CWE-704",
      description:
        "OCaml-style float division `/.` is not accepted by AffineScript — use unified `/` for both Int and Float"
    },
    %{
      id: :ocaml_style_float_mul,
      severity: :high,
      pattern: ~r/[a-zA-Z0-9_)\]]\s*\*\.\s/,
      cwe: "CWE-704",
      description:
        "OCaml-style float multiplication `*.` is not accepted by AffineScript — use unified `*` for both Int and Float"
    },
    %{
      id: :ocaml_style_float_add,
      severity: :high,
      pattern: ~r/[a-zA-Z0-9_)\]]\s*\+\.\s/,
      cwe: "CWE-704",
      description:
        "OCaml-style float addition `+.` is not accepted by AffineScript — use unified `+` for both Int and Float"
    },
    %{
      id: :ocaml_style_float_sub,
      severity: :high,
      pattern: ~r/[a-zA-Z0-9_)\]]\s*-\.\s/,
      cwe: "CWE-704",
      description:
        "OCaml-style float subtraction `-.` is not accepted by AffineScript — use unified `-` for both Int and Float"
    }
  ]

  @idris2_banned [
    %{
      id: :believe_me,
      severity: :critical,
      pattern: ~r/believe_me/,
      cwe: "CWE-704",
      description: "believe_me undermines formal verification"
    },
    %{
      id: :assert_total,
      severity: :high,
      pattern: ~r/assert_total/,
      cwe: "CWE-704",
      description: "assert_total bypasses totality checker"
    },
    %{
      id: :assert_smaller,
      severity: :high,
      pattern: ~r/assert_smaller/,
      cwe: "CWE-704",
      description: "assert_smaller bypasses termination checker"
    },
    %{
      id: :unsafe_perform_io,
      severity: :critical,
      pattern: ~r/unsafePerformIO/,
      cwe: "CWE-676",
      description: "unsafePerformIO breaks referential transparency"
    }
  ]

  @haskell_banned [
    %{
      id: :unsafe_coerce,
      severity: :critical,
      pattern: ~r/unsafeCoerce/,
      cwe: "CWE-704",
      description: "unsafeCoerce bypasses type system"
    },
    %{
      id: :unsafe_perform_io_hs,
      severity: :critical,
      pattern: ~r/unsafePerformIO/,
      cwe: "CWE-676",
      description: "unsafePerformIO breaks purity"
    },
    %{
      id: :undefined_error,
      severity: :high,
      pattern: ~r/\bundefined\b/,
      cwe: "CWE-754",
      description: "undefined/error causes runtime crash"
    }
  ]

  @ocaml_banned [
    %{
      id: :obj_magic_ocaml,
      severity: :critical,
      pattern: ~r/Obj\.magic/,
      cwe: "CWE-704",
      description: "Obj.magic bypasses type system"
    },
    %{
      id: :obj_repr,
      severity: :critical,
      pattern: ~r/Obj\.repr/,
      cwe: "CWE-704",
      description: "Obj.repr unsafe representation access"
    }
  ]

  @coq_banned [
    %{
      id: :admitted,
      severity: :critical,
      pattern: ~r/\bAdmitted\b/,
      cwe: "CWE-704",
      description: "Admitted leaves proof hole"
    },
    %{
      id: :coq_admit_tactic,
      severity: :critical,
      pattern: ~r/\badmit\b/,
      cwe: "CWE-704",
      description: "Coq admit tactic leaves goal unproven"
    },
    %{
      id: :coq_axiom,
      severity: :medium,
      pattern: ~r/\bAxiom\s/,
      cwe: "CWE-704",
      description: "User-defined Coq axiom -- not verified by kernel"
    }
  ]

  @lean_banned [
    %{
      id: :sorry,
      severity: :critical,
      pattern: ~r/\bsorry\b/,
      cwe: "CWE-704",
      description: "sorry leaves proof hole"
    },
    %{
      id: :lean_native_decide,
      severity: :high,
      pattern: ~r/\bnative_decide\b/,
      cwe: "CWE-704",
      description: "native_decide bypasses kernel checking via native code evaluation"
    },
    %{
      id: :lean_axiom,
      severity: :medium,
      pattern: ~r/\baxiom\s/,
      cwe: "CWE-704",
      description: "User-defined axiom -- not verified by Lean kernel"
    }
  ]

  @agda_banned [
    %{
      id: :agda_postulate,
      severity: :critical,
      # Agda names can contain hyphens, apostrophes and Unicode symbols.
      # A declaration keyword is a complete token, not a regex word inside
      # e.g. `no-unconditional-postulate-promotion`.
      pattern: ~r/(?<!\S)postulate(?!\S)/u,
      cwe: "CWE-704",
      description: "Agda postulate assumes without proof -- potential soundness hole"
    },
    %{
      id: :agda_type_in_type,
      severity: :critical,
      pattern: ~r/--type-in-type/,
      cwe: "CWE-704",
      description: "UNSOUND: --type-in-type collapses type hierarchy (Girard's paradox)"
    }
  ]

  @isabelle_banned [
    %{
      id: :isabelle_oops,
      severity: :high,
      pattern: ~r/\boops\b/,
      cwe: "CWE-704",
      description: "Isabelle oops -- intentionally incomplete proof"
    }
  ]

  @hol4_banned [
    %{
      id: :hol4_mk_thm,
      severity: :critical,
      pattern: ~r/\bmk_thm\b/,
      cwe: "CWE-704",
      description: "UNSOUND: mk_thm bypasses HOL4 kernel entirely"
    }
  ]

  @zig_patterns [
    %{
      id: :zig_ptr_cast,
      severity: :high,
      pattern: ~r/@ptrCast/,
      cwe: "CWE-704",
      description: "Zig @ptrCast performs unchecked pointer type conversion"
    },
    %{
      id: :zig_align_cast,
      severity: :high,
      pattern: ~r/@alignCast/,
      cwe: "CWE-704",
      description: "Zig @alignCast performs unchecked alignment cast"
    },
    %{
      id: :zig_int_to_ptr,
      severity: :high,
      pattern: ~r/@intToPtr/,
      cwe: "CWE-676",
      description: "Zig @intToPtr converts integer to pointer without safety checks"
    },
    %{
      id: :zig_bit_cast,
      severity: :medium,
      pattern: ~r/@bitCast/,
      cwe: "CWE-704",
      description: "Zig @bitCast reinterprets bits without type checking"
    },
    %{
      id: :zig_ptr_to_int,
      severity: :medium,
      pattern: ~r/@ptrToInt/,
      cwe: "CWE-676",
      description: "Zig @ptrToInt exposes raw pointer address"
    }
  ]

  @fstar_banned [
    %{
      id: :fstar_admit,
      severity: :critical,
      pattern: ~r/\badmit\b/,
      cwe: "CWE-704",
      description: "F* admit accepts goal without proof"
    },
    %{
      id: :fstar_assume,
      severity: :critical,
      pattern: ~r/\bassume\b/,
      cwe: "CWE-704",
      description: "F* assume introduces unverified assumption"
    }
  ]

  @ada_spark_patterns [
    %{
      id: :ada_pragma_suppress,
      severity: :high,
      pattern: ~r/pragma\s+Suppress/,
      cwe: "CWE-704",
      description: "Ada pragma Suppress disables runtime checks"
    },
    %{
      id: :ada_unchecked_conversion,
      severity: :high,
      pattern: ~r/Unchecked_Conversion/,
      cwe: "CWE-704",
      description: "Ada Unchecked_Conversion bypasses type safety"
    },
    %{
      id: :ada_unchecked_deallocation,
      severity: :high,
      pattern: ~r/Unchecked_Deallocation/,
      cwe: "CWE-401",
      description: "Ada Unchecked_Deallocation manual memory management"
    },
    %{
      id: :ada_unchecked_access,
      severity: :high,
      pattern: ~r/Unchecked_Access/,
      cwe: "CWE-676",
      description: "Ada Unchecked_Access bypasses accessibility checks"
    }
  ]

  # ---------------------------------------------------------------------------
  # Elixir Patterns -- runtime safety for BEAM code
  # ---------------------------------------------------------------------------

  @elixir_patterns [
    # System.cmd/3 in Elixir does NOT spawn a shell — it goes straight to
    # execvp(3), so interpolation inside the *args list* (positions 2+) is
    # safe regardless of input. Only the executable name itself can be
    # abused (substitute a different binary), so this rule only fires when
    # the first argument to System.cmd contains string interpolation.
    # Args-list interpolation like `System.cmd("gh", ["api", "repos/#{x}"])`
    # is the idiomatic safe form and does not match. See hypatia#237 triage.
    %{
      id: :elixir_system_cmd_dynamic_binary,
      severity: :high,
      pattern: ~r/System\.cmd\(\s*"[^"]*#\{/,
      cwe: "CWE-78",
      description: "System.cmd with interpolated executable name -- binary substitution risk"
    },
    # System.shell/1 *does* go through `sh -c`. Always a shell-injection
    # vector when given user input; flag any interpolation in the argument.
    %{
      id: :elixir_system_shell,
      severity: :critical,
      pattern: ~r/System\.shell\([^)]*#\{/,
      cwe: "CWE-78",
      description: "System.shell with interpolation -- shell injection risk"
    },
    # :os.cmd/1 goes through a shell. Same risk class as System.shell.
    %{
      id: :elixir_os_cmd,
      severity: :critical,
      pattern: ~r/:os\.cmd\([^)]*#\{/,
      cwe: "CWE-78",
      description: ":os.cmd with interpolation -- shell injection risk"
    },
    %{
      id: :elixir_code_eval,
      severity: :critical,
      pattern: ~r/Code\.eval_string|Code\.eval_quoted|Code\.eval_file/,
      cwe: "CWE-94",
      description: "Code.eval_* -- arbitrary code execution risk"
    },
    %{
      id: :elixir_send_unsanitised,
      severity: :high,
      pattern: ~r/:erlang\.binary_to_term\(/,
      cwe: "CWE-502",
      description: "binary_to_term without :safe option -- deserialization attack"
    },
    %{
      id: :elixir_atom_from_user,
      severity: :high,
      pattern: ~r/String\.to_atom\(/,
      cwe: "CWE-400",
      description:
        "String.to_atom with user input exhausts the atom table -- use String.to_existing_atom or a fixed map"
    },
    %{
      id: :elixir_wildcard_plug_cors,
      severity: :high,
      pattern: ~r/origin:\s*"\*"/,
      cwe: "CWE-942",
      description: "Plug CORS origin wildcard -- restrict to known origins"
    },
    %{
      id: :elixir_no_ssl_verify,
      severity: :high,
      pattern: ~r/verify:\s*:verify_none|ssl:\s*\[verify:\s*:verify_none\]/,
      cwe: "CWE-295",
      description: "SSL verify_none disables certificate validation -- MITM risk"
    },
    %{
      id: :elixir_port_open_shell,
      severity: :high,
      pattern: ~r/Port\.open\(\{:spawn,/,
      cwe: "CWE-78",
      description: "Port.open spawn -- validate command before execution"
    },
    %{
      id: :elixir_send_resp_no_escape,
      severity: :medium,
      pattern: ~r/send_resp\(.*#\{/,
      cwe: "CWE-79",
      description: "send_resp with interpolation -- potential XSS if HTML content type"
    }
  ]

  # ---------------------------------------------------------------------------
  # Erlang Patterns -- runtime safety for BEAM code
  # ---------------------------------------------------------------------------

  @erlang_patterns [
    %{
      id: :erlang_binary_to_term_unsafe,
      severity: :critical,
      pattern: ~r/\b(?:erlang:)?binary_to_term\(/,
      cwe: "CWE-502",
      description: "binary_to_term without safe decoding options -- deserialization attack"
    },
    %{
      id: :erlang_atom_from_untrusted,
      severity: :high,
      pattern: ~r/\b(?:erlang:)?(?:binary_to_atom|list_to_atom)\(/,
      cwe: "CWE-400",
      description: "Atom creation from untrusted input may exhaust atom table"
    },
    %{
      id: :erlang_command_exec,
      severity: :high,
      pattern: ~r/\bos:cmd\(|open_port\(\s*\{spawn,|erlang:open_port\(\s*\{spawn,/,
      cwe: "CWE-78",
      description: "Shell command execution from Erlang runtime -- validate input and avoid shell"
    },
    %{
      id: :erlang_tls_verify_none,
      severity: :high,
      pattern: ~r/ssl:connect\([^)]*\{verify,\s*verify_none\}/s,
      cwe: "CWE-295",
      description: "TLS verification disabled in ssl:connect -- MITM risk"
    },
    %{
      id: :erlang_insecure_httpc,
      severity: :medium,
      pattern: ~r/httpc:request\(\s*\"http:\/\//,
      cwe: "CWE-319",
      description: "Insecure HTTP request in Erlang code -- use HTTPS"
    }
  ]

  # ---------------------------------------------------------------------------
  # JavaScript/Web Security Patterns -- general JS/TS/Deno files
  # ---------------------------------------------------------------------------

  @javascript_patterns [
    %{
      id: :js_wildcard_cors,
      severity: :high,
      pattern: ~r/Access-Control-Allow-Origin["':\s]+\*/,
      cwe: "CWE-942",
      description: "Wildcard CORS -- restrict to specific origins or use env var"
    },
    %{
      id: :js_eval,
      severity: :critical,
      pattern: ~r/\beval\s*\(/,
      cwe: "CWE-94",
      description: "eval() -- arbitrary code execution"
    },
    %{
      id: :js_innerhtml,
      severity: :high,
      pattern: ~r/\.innerHTML\s*=/,
      cwe: "CWE-79",
      description: "innerHTML assignment -- XSS risk, use textContent or SafeDOM"
    },
    %{
      id: :js_document_write,
      severity: :high,
      pattern: ~r/document\.write\s*\(/,
      cwe: "CWE-79",
      description: "document.write -- XSS risk"
    },
    %{
      id: :js_exec_sync,
      severity: :high,
      # Only calls a shell parses:
      #   * execSync(, and exec( under a name the file imports from
      #     node:child_process ({exec}, {exec as run}, {exec: run}) --
      #     a local function named exec is not a shell;
      #   * <ns>.exec( / <ns>.execSync( where <ns> is the name the file binds
      #     node:child_process to (import * as ns / import ns / require /
      #     await import), the compiled TypeScript form `(0, ns.exec)(`, and
      #     require('child_process').exec( -- any argument shape;
      #   * spawn/spawnSync/execFile/execFileSync (or a name the file imports
      #     them as, or `(0, ns.spawn)(`) whose options object has its own
      #     `shell` key (bare or quoted) set to true or to a string. This is
      #     read by Hypatia.Rules.JsCallScan, not a regex: strings, templates
      #     and comments are skipped, and a `shell` key inside a nested
      #     object (`{env: {shell: 'x'}}`) is not the call's option.
      #     fork() ignores `shell`, so it is not here.
      # Importing node:child_process is not a finding, nor is a shell-free
      # call with an argv array, RegExp.exec, or a `shell` key outside a
      # process call. Bindings are read from the file before any inline
      # `hypatia:ignore` blanks a line, so ignoring the import line does not
      # hide the calls below it; every call counts, on its own line.
      # Not covered: a shell option passed through a variable, tainted argv to
      # a shell-free call, and the JsCallScan limits (a regex literal holding
      # a quote, a call inside a template's ${...}) (mathesis#90).
      pattern:
        ~r/\bexecSync\s*\(|require\(\s*['"](?:node:)?child_process['"]\s*\)\s*\.exec(?:Sync)?\s*\(/,
      bound_calls: :child_process,
      cwe: "CWE-78",
      description: "Shell execution -- validate input before passing to shell"
    },
    %{
      id: :js_deno_all_perms,
      severity: :high,
      pattern: ~r/deno\s+run\s+(-A|--allow-all)\b/,
      cwe: "CWE-250",
      description: "Deno -A grants all permissions -- use specific --allow-* flags"
    },
    %{
      id: :js_http_url_in_code,
      severity: :medium,
      pattern: ~r/["']http:\/\/(?!localhost|127\.0\.0\.1|0\.0\.0\.0)/,
      cwe: "CWE-319",
      description: "HTTP URL in code -- use HTTPS for non-localhost"
    },
    %{
      id: :js_hardcoded_secret,
      severity: :critical,
      pattern: ~r/(api_key|apiKey|secret|password|token)\s*[:=]\s*["'][a-zA-Z0-9+\/=]{8,}["']/,
      cwe: "CWE-798",
      description: "Possible hardcoded credential -- use environment variable"
    },
    %{
      id: :js_insecure_random_security_context,
      severity: :high,
      pattern: ~r/(?i)\b(?:session|token|nonce|secret|auth|csrf)\w*\b\s*[:=][^\n]*Math\.random\(/,
      cwe: "CWE-338",
      description:
        "Math.random() used for security-sensitive identifier/token generation -- use crypto.randomUUID or getRandomValues"
    }
  ]

  @shell_patterns [
    %{
      id: :shell_download_then_run,
      severity: :high,
      pattern: ~r/\b(?:curl|wget)\b[^\n|;]*\|\s*(?:sh|bash)\b/,
      cwe: "CWE-494",
      description:
        "Download-and-execute pattern (curl|wget pipe to shell) -- verify integrity before execution"
    },
    %{
      id: :shell_process_substitution_download_exec,
      severity: :high,
      pattern: ~r/\b(?:sh|bash)\s+<\(\s*(?:curl|wget)\b/,
      cwe: "CWE-494",
      description:
        "Process-substitution download-and-execute detected -- avoid executing remote scripts directly"
    }
  ]

  # ---------------------------------------------------------------------------
  # Cross-Language Patterns -- stub/placeholder detection
  # ---------------------------------------------------------------------------

  @stub_crypto_patterns [
    %{
      id: :stub_crypto_function,
      severity: :critical,
      pattern: ~r/stub:(sha|blake|argon|dilithium|kyber|chacha|hkdf|shake)/,
      cwe: "CWE-327",
      description: "Stub cryptographic implementation -- must not ship to production"
    },
    %{
      id: :stub_hash_return,
      severity: :critical,
      pattern: ~r/format!\("stub:/,
      cwe: "CWE-327",
      description: "Rust function returning stub value -- placeholder not real implementation"
    },
    %{
      id: :todo_crypto,
      severity: :high,
      pattern: ~r/TODO.*(?:Replace with real|implement|stub).*(?:hash|crypt|sign|verify|kdf)/i,
      cwe: "CWE-327",
      description: "TODO marker on cryptographic function -- not yet implemented"
    },
    %{
      id: :fake_signature,
      severity: :critical,
      pattern: ~r/fake|placeholder|dummy.*(?:signature|key|hash|cert|token)/i,
      cwe: "CWE-327",
      description: "Fake/placeholder cryptographic value"
    }
  ]

  # ---------------------------------------------------------------------------
  # Nickel Patterns -- config-time security and RSR policy enforcement
  # ---------------------------------------------------------------------------

  @nickel_patterns [
    # Excludes localhost / 127.0.0.1 / 0.0.0.0 — these are dev-time
    # references where TLS termination is conventionally absent and not a
    # security risk. Matches the same allowlist as the JS http URL rule.
    %{
      id: :ncl_http_url,
      severity: :high,
      # ⚠ Also excludes XML NAMESPACE URIs and DOCTYPE public identifiers.
      # `xmlns="http://www.freedesktop.org/standards/shared-mime-info"` and
      # `"-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/..."` are
      # IDENTIFIERS, not endpoints — the XML specification is explicit that a
      # namespace name is never dereferenced. Rewriting them to https would
      # change the identifier and BREAK the schema match, so this is not a
      # finding that could be acted on even in principle. Found in
      # k9-svc/register.ncl, which embeds mime-info and plist templates.
      pattern:
        ~r{(?<!xmlns)(?<!xmlns:[a-z])=\s*"http://(?!localhost|127\.0\.0\.1|0\.0\.0\.0|www\.w3\.org/|www\.apple\.com/DTDs/|www\.freedesktop\.org/standards/)},
      cwe: "CWE-319",
      description: "HTTP URL in Nickel config -- must use HTTPS"
    },
    %{
      id: :ncl_weak_hash,
      severity: :high,
      pattern: ~r/(md5:|sha1:)[a-fA-F0-9]+/,
      cwe: "CWE-328",
      description: "Weak hash (MD5/SHA-1) in config -- use SHA-256+"
    },
    %{
      id: :ncl_action_version_tag,
      severity: :medium,
      pattern: ~r/uses\s*=\s*"[^@]+@v\d+/,
      cwe: "CWE-829",
      description: "GitHub Action pinned by tag not SHA -- supply chain risk"
    },
    %{
      id: :ncl_banned_language_ref,
      severity: :high,
      pattern: ~r/language\s*=\s*"(typescript|go|python|java|kotlin|swift|dart)"/,
      cwe: "CWE-1104",
      description: "Banned language referenced in Nickel build target"
    },
    # REMOVED 2026-05-28: :ncl_missing_spdx — exact duplicate of
    # security_errors/missing_spdx which already covers any file type.
    # Nickel files have no scope distinction worth a separate rule. See
    # Hypatia audit 2026-05-28, Part 3.3.
    %{
      id: :ncl_k9_missing_pedigree,
      severity: :high,
      pattern: ~r/\AK9!(?!.*pedigree\s*=).+\z/s,
      cwe: "CWE-1104",
      description: "K9 contractile missing pedigree section"
    },
    %{
      id: :ncl_hardcoded_secret,
      severity: :critical,
      pattern: ~r/password\s*=\s*"[^"]+"|api_key\s*=\s*"[^"]+"|secret\s*=\s*"[^"]+"/,
      cwe: "CWE-798",
      description: "Hardcoded credential in Nickel config -- use SecretRef"
    },
    %{
      id: :ncl_docker_not_podman,
      severity: :low,
      pattern: ~r/docker\s|docker\.io|dockerfile/i,
      cwe: "CWE-1104",
      description:
        "Docker reference in Nickel config -- Podman/Containerfile highly preferred (Docker permitted)"
    }
  ]

  @doc """
  Returns the list of dangerous code patterns for the specified language.

  Each pattern includes an ID, severity level, regex pattern, CWE identifier,
  and human-readable description. Returns an empty list for unsupported languages.

  ## Examples

      iex> patterns_for_language("rust")
      [%{id: :unwrap_without_check, severity: :high, ...}, ...]

      iex> patterns_for_language("unknown")
      []
  """
  def patterns_for_language("rust"), do: @rust_patterns
  def patterns_for_language("rescript"), do: @rescript_patterns
  def patterns_for_language("affine"), do: @affine_hand_port_patterns
  def patterns_for_language("affinescript"), do: @affine_hand_port_patterns
  def patterns_for_language("idris2"), do: @idris2_banned
  def patterns_for_language("haskell"), do: @haskell_banned
  def patterns_for_language("ocaml"), do: @ocaml_banned
  def patterns_for_language("coq"), do: @coq_banned
  def patterns_for_language("lean"), do: @lean_banned
  def patterns_for_language("agda"), do: @agda_banned
  def patterns_for_language("isabelle"), do: @isabelle_banned
  def patterns_for_language("hol4"), do: @hol4_banned
  def patterns_for_language("zig"), do: @zig_patterns
  def patterns_for_language("fstar"), do: @fstar_banned
  def patterns_for_language("ada"), do: @ada_spark_patterns
  def patterns_for_language("spark"), do: @ada_spark_patterns
  def patterns_for_language("nickel"), do: @nickel_patterns
  def patterns_for_language("elixir"), do: @elixir_patterns
  def patterns_for_language("erlang"), do: @erlang_patterns
  def patterns_for_language("javascript"), do: @javascript_patterns
  def patterns_for_language("typescript"), do: @javascript_patterns
  def patterns_for_language("shell"), do: @shell_patterns
  def patterns_for_language("bash"), do: @shell_patterns
  def patterns_for_language(_), do: []

  @doc """
  Scans source code content for dangerous patterns in the specified language.

  Strips test blocks and lazy initialiser contexts before matching patterns.
  For rules with `:context => :runtime_path`, only runtime-path code is scanned
  (e.g., excludes one-time `LazyLock` initialisers for Rust `.expect()` checks).

  Returns a list of findings, each with rule ID, severity, CWE, description, and occurrence count.

  ## Examples

      iex> scan_content("fn main() { x.unwrap() }", "rust")
      [%{rule: :unwrap_without_check, severity: :high, cwe: "CWE-754", ...}]
  """
  def scan_content(content, language) do
    scannable = strip_inline_test_blocks(content, language)
    runtime_only = strip_lazy_initialisers(scannable, language)
    # Every stripper above is line-count-preserving (whole-line comment
    # removal keeps the newline; lazy-elision pads with the elided span's
    # newlines), so a byte offset in `subject` maps to the same line number
    # as in `content` — and in the raw line array below. If a future stripper
    # breaks that invariant it must say so here.
    orig_lines = String.split(content, "\n")
    # A tuple gives constant-time access by line number; `Enum.at/3` on the
    # list made every rule quadratic in file length.
    orig_tuple = List.to_tuple(orig_lines)

    patterns_for_language(language)
    |> Enum.flat_map(fn rule ->
      subject =
        cond do
          rule.id == :agda_postulate -> agda_declaration_subject(content)
          Map.get(rule, :context) == :runtime_path -> runtime_only
          true -> scannable
        end

      # Some patterns need line context to distinguish executable code from
      # quoted guidance or comments. Apply the same central suppression oracle
      # used by the CLI before aggregating occurrences; otherwise a file-level
      # finding survives even though every matching line is known-safe.
      # Rejected lines are BLANKED, not dropped — dropping would shift every
      # subsequent line number (the main.zig:1 class of defect, issue #834).
      subject =
        if rule.id == :shell_download_then_run do
          subject
          |> String.split("\n")
          |> Enum.with_index(1)
          |> Enum.map(fn {line, line_number} ->
            if Hypatia.ScannerSuppression.context_safe_line?(
                 "shell_download_then_run",
                 line,
                 line_number
               ) do
              ""
            else
              line
            end
          end)
          |> Enum.join("\n")
        else
          subject
        end

      # Inline `hypatia:ignore <rule>` / `hypatia: allow <rule>` directives
      # suppress the rule per line (directive line or the line below it),
      # with the ORIGINAL lines — the directive itself is usually a comment
      # and has been stripped from `subject` for matching purposes.
      subject =
        subject
        |> String.split("\n")
        |> Enum.with_index(1)
        |> Enum.map(fn {line, line_number} ->
          raw = line_at(orig_tuple, line_number, line)
          prev = line_at(orig_tuple, line_number - 1, nil)

          if Hypatia.ScannerSuppression.inline_allowed?(
               raw,
               prev,
               "code_safety",
               to_string(rule.id)
             ) do
            ""
          else
            line
          end
        end)
        |> Enum.join("\n")

      # A documented `unsafe {` (a `SAFETY:` comment block directly above the
      # line where the match starts) is not a finding; nor is `unsafe {`
      # inside a string literal. Matches are excused after the scan, so a
      # block whose brace is on the next line is judged as one block.
      matches = rule_matches(rule, subject, content)

      matches =
        if rule.id == :unsafe_block,
          do: reject_excused_unsafe(subject, orig_lines, matches),
          else: matches

      case matches do
        [] ->
          []

        matches ->
          # Matches arrive in offset order, so one pass through the newline
          # offsets gives every line number.
          newlines = subject |> :binary.matches("\n") |> Enum.map(&elem(&1, 0))

          {lines, _} =
            Enum.map_reduce(matches, {newlines, 1, 0}, fn [{off, _} | _], pos ->
              {_, line_number, _} = pos = advance_line(pos, off)
              {line_number, pos}
            end)

          lines = Enum.uniq(lines)

          [
            %{
              rule: rule.id,
              severity: rule.severity,
              cwe: rule.cwe,
              description: rule.description,
              occurrences: length(matches),
              lines: lines
            }
          ]
      end
    end)
  end

  # Drops each `unsafe {` match that is inside a string literal on its line,
  # or whose nearest non-blank lines above are a comment block naming
  # `SAFETY:`. Matches arrive in order, so the line number is advanced once
  # through the newline offsets, and the trimmed source lines sit in a tuple:
  # the work per match is the few lines read, not the whole prefix.
  @doc false
  def reject_excused_unsafe(subject, orig_lines, matches) do
    lines = orig_lines |> Enum.map(&String.trim/1) |> List.to_tuple()
    newlines = subject |> :binary.matches("\n") |> Enum.map(&elem(&1, 0))

    {kept, _} =
      Enum.flat_map_reduce(matches, {newlines, 1, 0}, fn [{off, _} | _] = match, pos ->
        {_, line_number, line_start} = pos = advance_line(pos, off)
        prefix = binary_part(subject, line_start, off - line_start)

        if inside_string?(prefix) or safety_comment_above?(lines, line_number - 2),
          do: {[], pos},
          else: {[match], pos}
      end)

    kept
  end

  defp advance_line({[nl | rest], line, _start}, off) when nl < off,
    do: advance_line({rest, line + 1, nl + 1}, off)

  defp advance_line(pos, _off), do: pos

  # The 1-based line `n` of the source tuple, or `default` when out of range.
  defp line_at(tuple, n, _default) when n >= 1 and n <= tuple_size(tuple),
    do: elem(tuple, n - 1)

  defp line_at(_tuple, _n, default), do: default

  # An odd number of unescaped double quotes before the match means it is
  # inside a string on this line. Character literals ('"', '\\"') are removed
  # first so they do not count as string delimiters. Escape pairs (`\x`) are
  # then removed left to right, so `"\\"` still ends with a real quote.
  # Multi-line and raw (`r#"..."#`) strings are not tracked.
  defp inside_string?(prefix) do
    prefix
    |> String.replace(~r/'(?:\\.|[^'\\])'/, "")
    |> String.replace(~r/\\./, "")
    |> String.graphemes()
    |> Enum.count(&(&1 == "\""))
    |> rem(2) == 1
  end

  # The nearest non-blank lines above index `i`, past any attributes (single-
  # or multi-line), must be a comment block whose comment LABELS itself
  # `SAFETY:` (`// SAFETY: ...`, `/* SAFETY: ...`, ` * SAFETY: ...`). A
  # comment that only mentions the word does not count.
  defp safety_comment_above?(lines, i) do
    block = collect_comment_block(lines, skip_blanks_and_attributes(lines, i))

    # A ` * ...` continuation line counts only inside a real /* block.
    block_ok =
      not Enum.any?(block, &String.starts_with?(&1, "*")) or
        Enum.any?(block, &String.starts_with?(&1, "/*"))

    block_ok and Enum.any?(block, &Regex.match?(~r{^(?://+!?|/\*+!?|\*)\s*SAFETY:}, &1))
  end

  # Walks up from index `i` past blank lines and attributes; returns the index
  # of the first other line (-1 at the top). An attribute that spans lines
  # ends with `]` on a line that does not start with `#[`; skip up to its `#[`.
  # A one-line attribute with code after its `]` is a boundary, not skipped.
  defp skip_blanks_and_attributes(_lines, i) when i < 0, do: i

  defp skip_blanks_and_attributes(lines, i) do
    line = elem(lines, i)

    cond do
      line == "" ->
        skip_blanks_and_attributes(lines, i - 1)

      String.starts_with?(line, "#[") ->
        if attribute_end?(line), do: skip_blanks_and_attributes(lines, i - 1), else: i

      attribute_end?(line) ->
        case find_up(lines, i - 1, &String.starts_with?(&1, "#[")) do
          nil -> i
          j -> skip_blanks_and_attributes(lines, j - 1)
        end

      true ->
        i
    end
  end

  # The line ends an attribute: its last code character is `]`, with at most
  # a trailing `//` comment after it.
  defp attribute_end?(line), do: Regex.match?(~r{\]\s*(//.*)?$}, line)

  # Collects the comment lines from index `i` upwards (nearest first). A line
  # that closes a block comment takes every line back to the line that opens
  # it, so unstarred continuation lines count. A block opened after code ends
  # the search.
  defp collect_comment_block(_lines, i) when i < 0, do: []

  defp collect_comment_block(lines, i) do
    line = elem(lines, i)

    cond do
      String.ends_with?(line, "*/") and not String.contains?(line, "/*") ->
        with j when is_integer(j) <- find_up(lines, i - 1, &String.contains?(&1, "/*")),
             "/*" <> _ <- elem(lines, j) do
          Enum.map(i..j//-1, &elem(lines, &1)) ++ collect_comment_block(lines, j - 1)
        else
          _ -> []
        end

      comment_line?(line) ->
        [line | collect_comment_block(lines, i - 1)]

      true ->
        []
    end
  end

  # The nearest index at or above `i` whose line satisfies `fun`, or nil.
  defp find_up(_lines, i, _fun) when i < 0, do: nil

  defp find_up(lines, i, fun),
    do: if(fun.(elem(lines, i)), do: i, else: find_up(lines, i - 1, fun))

  # `//`, `/*` (with no code after a closing `*/`), a block-comment
  # continuation (`*` then space or end of line: `*boxed = 1;` is code), or a
  # line closing a block comment with no code after the `*/`.
  defp comment_line?(line) do
    String.starts_with?(line, "//") or
      (String.starts_with?(line, "/*") and
         (String.ends_with?(line, "*/") or not String.contains?(line, "*/"))) or
      Regex.match?(~r{^\*(\s|$)}, line) or
      (String.ends_with?(line, "*/") and not String.contains?(line, "/*"))
  end

  @doc false
  # Removes the bodies of one-time lazy initialisers before matching rules that
  # are specifically about work repeated on a hot path.
  #
  #     static RE: LazyLock<Regex> = LazyLock::new(|| Regex::new(..).expect(..));
  #
  # runs once on first access, so an `.expect(` inside it is not a hot-path
  # concern. Matching it produces a finding whose only honest remediation is
  # "you already did this". Brace-counting from the initialiser opener keeps the
  # rest of the file scannable, so a genuine per-call `.expect(` two lines later
  # is still caught.
  def strip_lazy_initialisers(content, language) when language in ["rust"] do
    elide_lazy_inits(content, 0, [])
  end

  def strip_lazy_initialisers(content, _language), do: content

  # ⚠ A COUNTER, NOT A REGEX. This previously used a fixed-depth pattern that
  # handled two levels of nested parentheses. Regexes cannot count, and the
  # nesting here is unbounded because the elided body contains a REGEX LITERAL:
  #
  #     LazyLock::new(|| Regex::new(r"\[\|\s*((?:'[A-Za-z]+\s*,?\s*)*)\|]").expect(..))
  #
  # That pattern's own `((?:...)*)` is one level deeper than the approximation
  # allowed, so the initialiser was NOT elided and its `.expect(` was reported
  # as `expect_in_hot_path` — on a `LazyLock` body, which by definition runs
  # once. Measured 2026-08-07 in k9-svc/lsp: four of five statics elided and the
  # fifth did not, purely because its pattern had one more capture group.
  #
  # ⚠ RUST STRING LITERALS ARE HONOURED. A raw string `r"..."` or `r#"..."#`
  # routinely contains unbalanced parentheses — a regex like `r"\("` would
  # otherwise desynchronise the count and swallow the remainder of the file,
  # silently blinding every code_safety rule after it. Counting must therefore
  # know where strings begin and end.
  @lazy_openers ~r/(?:LazyLock|OnceLock|Lazy|OnceCell)::new\s*\(\s*\|\|/

  defp elide_lazy_inits(content, from, acc) do
    case Regex.run(@lazy_openers, content, offset: from, return: :index) do
      nil ->
        IO.iodata_to_binary(
          Enum.reverse([binary_part(content, from, byte_size(content) - from) | acc])
        )

      [{start, len} | _] ->
        open_paren = find_open_paren(content, start)

        case match_paren(content, open_paren + 1, 1) do
          nil ->
            elide_lazy_inits(content, start + len, [
              binary_part(content, from, start + len - from) | acc
            ])

          close ->
            before = binary_part(content, from, start - from)
            # Keep the elided span's newline count so byte-offset → line
            # mapping stays truthful for every line after the initialiser.
            span = binary_part(content, start, close + 1 - start)
            nls = span |> :binary.matches("\n") |> length()
            elided = "LAZY_INIT_ELIDED" <> String.duplicate("\n", nls)
            elide_lazy_inits(content, close + 1, [elided, before | acc])
        end
    end
  end

  # Byte offset of the `(` that opens the initialiser call.
  defp find_open_paren(content, from) do
    rest = binary_part(content, from, byte_size(content) - from)
    from + (rest |> :binary.match("(") |> elem(0))
  end

  # Walk forward tracking paren depth, skipping over Rust string literals.
  # Returns the offset of the closing paren, or nil if unbalanced.
  defp match_paren(content, pos, depth) when depth > 0 do
    if pos >= byte_size(content) do
      nil
    else
      case string_start(content, pos) do
        {:raw, hashes} ->
          match_paren(content, skip_raw_string(content, pos, hashes), depth)

        :plain ->
          match_paren(content, skip_string(content, pos + 1), depth)

        :no ->
          case binary_part(content, pos, 1) do
            "(" -> match_paren(content, pos + 1, depth + 1)
            ")" when depth == 1 -> pos
            ")" -> match_paren(content, pos + 1, depth - 1)
            _ -> match_paren(content, pos + 1, depth)
          end
      end
    end
  end

  # Is a string literal starting at `pos`?
  #
  # ⚠ RAW STRINGS MUST BE RECOGNISED SEPARATELY. Rust's `r#"..."#` form exists
  # precisely so a literal may contain `"` — and regex patterns use it for
  # exactly that, e.g. `r#"(install|deploy)\s*=\s*"([^"]*)""#`. Treating its
  # embedded quotes as string delimiters desynchronises the scan, which then
  # miscounts parentheses and either stops eliding or swallows the rest of the
  # file. Measured: this exact pattern in k9-svc/lsp survived elision after the
  # plain-string case was already handled.
  defp string_start(content, pos) do
    cond do
      binary_part(content, pos, 1) == "\"" ->
        :plain

      binary_part(content, pos, 1) == "r" ->
        hashes = count_hashes(content, pos + 1, 0)
        at = pos + 1 + hashes

        if at < byte_size(content) and binary_part(content, at, 1) == "\"" do
          {:raw, hashes}
        else
          :no
        end

      true ->
        :no
    end
  end

  defp count_hashes(content, pos, n) do
    if pos < byte_size(content) and binary_part(content, pos, 1) == "#" do
      count_hashes(content, pos + 1, n + 1)
    else
      n
    end
  end

  # Skip past `r###"..."###`, matching the same number of hashes.
  defp skip_raw_string(content, pos, hashes) do
    terminator = "\"" <> String.duplicate("#", hashes)
    body_start = pos + 1 + hashes + 1

    case :binary.match(content, terminator, scope: {body_start, byte_size(content) - body_start}) do
      {at, len} -> at + len
      :nomatch -> byte_size(content)
    end
  end

  # Skip to just past the closing quote of a plain string, honouring escapes.
  defp skip_string(content, pos) do
    cond do
      pos >= byte_size(content) -> pos
      binary_part(content, pos, 1) == "\\" -> skip_string(content, pos + 2)
      binary_part(content, pos, 1) == "\"" -> pos + 1
      true -> skip_string(content, pos + 1)
    end
  end

  # For Rust:
  #
  #   1. Strip the trailing `#[cfg(test)] mod tests { ... }` block — it
  #      lives at EOF by convention and contains `.unwrap()` / `panic!` /
  #      fixture credentials that would be unsafe in production but are
  #      normal in test code.
  #
  #   2. Strip whole-line comments — plain `//`, doc `///`, and inner
  #      `//!` — plus `/* ... */` blocks that occupy whole lines.
  #      Documentation and commented-out code routinely contain
  #      `.unwrap()` / `panic!` / etc.; Rust was the ONE scanned language
  #      with no plain-comment stripping, so `// TODO: replace this
  #      .unwrap() with ?` produced HIGH-severity findings (the known
  #      unwrap-rule-matches-comments defect; same family as
  #      structural_drift's strip_full_line_comments/2).
  #
  # Inline `#[cfg(test)] fn …` items in the middle of a file aren't
  # stripped (rare), and the per-rule severity downgrade in
  # `Hypatia.CLI.cli_context_severity/3` still applies in those cases.
  defp strip_inline_test_blocks(content, "rust") do
    content
    |> strip_after_cfg_test()
    |> strip_rust_line_comments()
    |> strip_rust_whole_line_block_comments()
  end

  # Idris2: strip `|||` doc-comments, `--` line comments, and `{- ... -}`
  # block comments. Without this, docstrings like
  # `||| Zero `believe_me` / `idris_crash`.` trigger the believe_me /
  # assert_total / postulate regexes — false positives in every `proven`
  # Safe*/Proofs.idr docstring.
  defp strip_inline_test_blocks(content, "idris2") do
    content
    |> strip_idris2_doc_and_line_comments()
    |> strip_haskell_style_block_comments()
  end

  # Coq, Isabelle, HOL4, F*: ML-style `(* ... *)` block comments. Strips
  # docstring-style mentions of `Admitted`, `admit`, `Axiom`, `oops`,
  # `mk_thm`, `assume` that survive in proof-script comments (e.g.
  # `(* no Admitted here *)` legitimately documenting absence of admit).
  defp strip_inline_test_blocks(content, lang)
       when lang in ["coq", "isabelle", "hol4", "fstar"] do
    strip_ml_style_block_comments(content)
  end

  # Lean: `--` line comments + `/- ... -/` block comments.
  defp strip_inline_test_blocks(content, "lean") do
    content
    |> strip_dashdash_line_comments()
    |> strip_lean_block_comments()
  end

  # Agda: `--` line comments + `{- ... -}` block comments.
  defp strip_inline_test_blocks(content, "agda") do
    content
    |> strip_dashdash_line_comments()
    |> strip_haskell_style_block_comments()
  end

  # Haskell: `--` line comments + `{- ... -}` block comments.
  defp strip_inline_test_blocks(content, "haskell") do
    content
    |> strip_dashdash_line_comments()
    |> strip_haskell_style_block_comments()
  end

  # OCaml: ML-style `(* ... *)` block comments.
  defp strip_inline_test_blocks(content, "ocaml") do
    strip_ml_style_block_comments(content)
  end

  # Zig: `//` line comments (`///` doc, `//!` doc-as-module included). Zig has
  # no block comments. Without this, docs and comments in .zig files describing
  # `@ptrCast` / `@alignCast` / `@intToPtr` trip the Zig patterns — the
  # main.zig:1 false positives of issue #834. Whole-line stripping preserves
  # line numbering (the newline is not part of the match).
  defp strip_inline_test_blocks(content, "zig") do
    strip_rust_line_comments(content)
  end

  defp strip_inline_test_blocks(content, _other), do: content

  # Agda's declaration keyword needs lexical boundaries: comments separate
  # tokens, nest, and can follow code on the same line. String literals can
  # contain comment markers and the word "postulate" without declaring one.
  # Mask only non-code text for this rule, preserving every newline for
  # source locations and inline-suppression checks. Other rules keep their
  # existing subjects. Reference: Agda manual, language/lexical-structure.html.
  defp agda_declaration_subject(content) do
    content
    |> String.replace_prefix("\uFEFF", "   ")
    |> mask_agda_noncode(:code, [])
    |> IO.iodata_to_binary()
  end

  defp mask_agda_noncode(<<>>, _state, acc), do: Enum.reverse(acc)

  defp mask_agda_noncode("--" <> rest, :code, acc),
    do: mask_agda_noncode(rest, :line_comment, ["  " | acc])

  defp mask_agda_noncode("{-" <> rest, :code, acc),
    do: mask_agda_noncode(rest, {:block_comment, 1}, ["  " | acc])

  # A double quote used as a character must not open a string and hide
  # declarations after it. Other character literals contain no bare quote.
  defp mask_agda_noncode(<<39, 34, 39, rest::binary>>, :code, acc),
    do: mask_agda_noncode(rest, :code, ["   " | acc])

  defp mask_agda_noncode(<<39, 92, 34, 39, rest::binary>>, :code, acc),
    do: mask_agda_noncode(rest, :code, ["    " | acc])

  defp mask_agda_noncode(<<34, rest::binary>>, :code, acc),
    do: mask_agda_noncode(rest, :string, [" " | acc])

  defp mask_agda_noncode("\n" <> rest, :line_comment, acc),
    do: mask_agda_noncode(rest, :code, ["\n" | acc])

  defp mask_agda_noncode("{-" <> rest, {:block_comment, depth}, acc),
    do: mask_agda_noncode(rest, {:block_comment, depth + 1}, ["  " | acc])

  defp mask_agda_noncode("-}" <> rest, {:block_comment, 1}, acc),
    do: mask_agda_noncode(rest, :code, ["  " | acc])

  defp mask_agda_noncode("-}" <> rest, {:block_comment, depth}, acc),
    do: mask_agda_noncode(rest, {:block_comment, depth - 1}, ["  " | acc])

  defp mask_agda_noncode(<<92, byte, rest::binary>>, :string, acc),
    do: mask_agda_noncode(rest, :string, [[" ", agda_mask_byte(byte)] | acc])

  defp mask_agda_noncode(<<34, rest::binary>>, :string, acc),
    do: mask_agda_noncode(rest, :code, [" " | acc])

  defp mask_agda_noncode(<<byte, rest::binary>>, :code, acc),
    do: mask_agda_noncode(rest, :code, [<<byte>> | acc])

  defp mask_agda_noncode(<<byte, rest::binary>>, state, acc),
    do: mask_agda_noncode(rest, state, [agda_mask_byte(byte) | acc])

  defp agda_mask_byte(byte) when byte in [10, 13], do: <<byte>>
  defp agda_mask_byte(_byte), do: " "

  defp strip_after_cfg_test(content) do
    case :binary.match(content, "#[cfg(test)]") do
      :nomatch -> content
      {pos, _len} -> binary_part(content, 0, pos)
    end
  end

  # Whole-line `//` comments (subsumes the `///` / `//!` doc forms).
  # Deliberately line-anchored like every other language's stripper here:
  # trailing comments after code and `//` inside string literals
  # ("https://…") are left alone — mid-line stripping would corrupt code.
  defp strip_rust_line_comments(content) do
    Regex.replace(~r{^[ \t]*//[^\n]*$}m, content, "")
  end

  # `/* ... */` blocks occupying whole lines (start-of-line through
  # end-of-line, possibly spanning lines). Inline blocks after code are
  # left alone, same conservative posture as above. The newlines inside a
  # block are kept, so line numbers after it stay correct.
  defp strip_rust_whole_line_block_comments(content) do
    Regex.replace(~r{^[ \t]*/\*.*?\*/[ \t]*$}sm, content, fn block ->
      String.duplicate("\n", length(:binary.matches(block, "\n")))
    end)
  end

  # Idris2 `|||` doc-comments (one or more on consecutive lines) AND
  # `--` line comments. The `|||` form is the docstring marker; `||` is
  # the boolean OR operator and is NOT touched (regex requires 3+ pipes).
  defp strip_idris2_doc_and_line_comments(content) do
    content
    |> then(&Regex.replace(~r{^[ \t]*\|\|\|[^\n]*$}m, &1, ""))
    |> then(&Regex.replace(~r{^[ \t]*--[^\n]*$}m, &1, ""))
  end

  defp strip_dashdash_line_comments(content) do
    Regex.replace(~r{^[ \t]*--[^\n]*$}m, content, "")
  end

  # ML-style `(* ... *)` block comments. Greedy `.*?` with `s` flag for
  # multi-line. Non-nested — Coq nesting is rare in audit-relevant text.
  defp strip_ml_style_block_comments(content) do
    Regex.replace(~r{\(\*.*?\*\)}s, content, "")
  end

  # Haskell / Agda / Idris2 `{- ... -}` block comments.
  defp strip_haskell_style_block_comments(content) do
    Regex.replace(~r{\{-.*?-\}}s, content, "")
  end

  # Lean `/- ... -/` block comments.
  defp strip_lean_block_comments(content) do
    Regex.replace(~r{/-.*?-/}s, content, "")
  end

  # ---------------------------------------------------------------------------
  # Container Security Patterns
  # ---------------------------------------------------------------------------

  @container_patterns [
    %{
      id: :env_var_injection,
      severity: :critical,
      pattern: ~r/Command::new\(.*env::var/s,
      cwe: "CWE-78",
      description: "Environment variable in Command::new without validation"
    },
    %{
      id: :shell_unquoted,
      severity: :critical,
      pattern: ~r/exec\s+\$[A-Z_]+[^"]/,
      cwe: "CWE-78",
      description: "Unquoted shell variable in exec"
    },
    %{
      id: :wildcard_cors,
      severity: :critical,
      pattern: ~r/Access-Control-Allow-Origin.*\*/,
      cwe: "CWE-942",
      description: "Wildcard CORS allowing any origin"
    },
    %{
      id: :default_to_root,
      severity: :critical,
      pattern: ~r/uid\s*[:=]\s*0\b/,
      cwe: "CWE-250",
      description: "Default to root UID"
    },
    %{
      id: :path_traversal_risk,
      severity: :high,
      pattern: ~r/user_input.*[\/\\]/,
      cwe: "CWE-22",
      description: "Path traversal risk with user input"
    },
    %{
      id: :permissive_bypass,
      severity: :high,
      pattern: ~r/[Pp]ermissive.*continue|[Aa]udit.*mode/,
      cwe: "CWE-863",
      description: "Permissive/audit mode continues after verification failure"
    }
  ]

  @doc """
  Returns the list of container security patterns.

  Detects issues in Dockerfiles, Containerfiles, and container orchestration configs.
  """
  def container_patterns, do: @container_patterns

  # ---------------------------------------------------------------------------
  # RSR Compliance Patterns (structural, not content-based)
  # ---------------------------------------------------------------------------

  @banned_file_extensions [
    %{
      id: :python_file,
      severity: :critical,
      glob: "*.py",
      language: "Python",
      replacement: "Julia/Rust/AffineScript",
      description: "Python file detected -- banned language"
    },
    %{
      id: :typescript_file,
      severity: :critical,
      glob: "*.ts",
      language: "TypeScript",
      replacement: "ReScript",
      description: "TypeScript file detected -- banned language"
    },
    %{
      id: :golang_file,
      severity: :critical,
      glob: "*.go",
      language: "Go",
      replacement: "Rust",
      description: "Go file detected -- banned language"
    }
  ]

  # Descriptile deeds (A2ML is fully retired, 13/12/2026): these belong
  # in .machine_readable/descriptiles/, or as clauses of the chora deed.
  @scm_canonical_dir ".machine_readable/descriptiles"
  @scm_file_names ~w(STATE.deed META.deed ECOSYSTEM.deed AGENTIC.deed NEUROSYM.deed PLAYBOOK.deed LANGUAGES.deed)

  @doc """
  Returns the list of banned file extensions with severity and replacement suggestions.
  """
  def banned_file_extensions, do: @banned_file_extensions

  @doc """
  Returns the list of canonical descriptile deed file names.

  These files should only appear in `.machine_readable/descriptiles/`.
  """
  def scm_file_names, do: @scm_file_names

  @doc "Check for missing forbid(unsafe_code) in Rust entry points"
  def check_rust_safety(file_list, file_contents \\ %{}) do
    Enum.flat_map(file_list, fn f ->
      basename = Path.basename(f)

      if basename in ["lib.rs", "main.rs"] do
        content = Map.get(file_contents, f, "")

        if content != "" and not String.contains?(content, "#![forbid(unsafe_code)]") do
          [
            %{
              rule: :missing_forbid_unsafe,
              severity: :low,
              description: "Rust entry point missing #![forbid(unsafe_code)]",
              file: f
            }
          ]
        else
          []
        end
      else
        []
      end
    end)
  end

  @doc "Check if any descriptile deeds exist outside .machine_readable/descriptiles/"
  def check_scm_locations(file_list) do
    Enum.flat_map(@scm_file_names, fn scm ->
      file_list
      |> Enum.filter(fn f ->
        String.ends_with?(f, "/" <> scm) and
          not String.contains?(f, @scm_canonical_dir <> "/" <> scm)
      end)
      |> Enum.map(fn f ->
        %{
          rule: :scm_wrong_location,
          severity: :critical,
          description: "#{scm} found outside #{@scm_canonical_dir}/",
          file: f,
          expected_dir: @scm_canonical_dir
        }
      end)
    end)
  end

  @doc "Advise Containerfile over Dockerfile naming (highly preferred; Docker permitted)"
  def check_dockerfile_naming(file_list) do
    file_list
    |> Enum.filter(fn f ->
      basename = Path.basename(f)
      basename == "Dockerfile" or String.starts_with?(basename, "Dockerfile.")
    end)
    |> Enum.map(fn f ->
      %{
        rule: :dockerfile_not_containerfile,
        severity: :low,
        description:
          "Dockerfile detected -- Containerfile highly preferred (Docker permitted; rename unless a specific tool requires the Dockerfile name)",
        file: f
      }
    end)
  end

  @doc """
  Scans container code (Dockerfile/Containerfile) for security issues.

  Checks for patterns like missing USER directives, apt without --no-install-recommends,
  and other container-specific anti-patterns.
  """
  def scan_container_code(content) do
    Enum.flat_map(@container_patterns, fn rule ->
      if Regex.match?(rule.pattern, content) do
        [%{rule: rule.id, severity: rule.severity, cwe: rule.cwe, description: rule.description}]
      else
        []
      end
    end)
  end

  @doc "Scan for stub/placeholder cryptographic implementations"
  def scan_stub_crypto(content) do
    Enum.flat_map(@stub_crypto_patterns, fn rule ->
      case Regex.scan(rule.pattern, content) do
        [] ->
          []

        matches ->
          [
            %{
              rule: rule.id,
              severity: rule.severity,
              cwe: rule.cwe,
              description: rule.description,
              occurrences: length(matches)
            }
          ]
      end
    end)
  end

  @doc """
  Returns the list of stub/placeholder cryptographic implementation patterns.

  Used to detect insecure placeholder crypto that should never reach production.
  """
  def stub_crypto_patterns, do: @stub_crypto_patterns

  # A file's bindings of node:child_process. A regex cannot carry a binding
  # to every later call (a match consumes it), so the rule's pattern is
  # widened per file:
  #   * namespaces (`import * as cp from`, `import cp from`,
  #     `const cp = require(...)`) add `cp.exec(` and `cp.execSync(`;
  #   * destructured exec or execSync (`import {exec, execSync as run}
  #     from`, `const {exec: run} = require(...)`) adds `exec(` / `run(`;
  #   * a renamed spawn/spawnSync/execFile/execFileSync (`{spawn as run}`)
  #     is handed to JsCallScan, like the unrenamed names.
  # `require(...)` may also be `import(...)` or `await import(...)`.
  # Regex sources, compiled at call time: a compiled regex in a module
  # attribute does not survive OTP 28.
  @cp_source ~S|['"](?:node:)?child_process['"]|
  @cp_load ~S/(?:require|(?:await\s+)?import)\(\s*/
  @cp_namespace ~S|(?:import\s+(?:\*\s+as\s+)?([A-Za-z_$][\w$]*)\s+from\s*| <>
                  @cp_source <>
                  ~S/|(?:const|let|var)\s+([A-Za-z_$][\w$]*)\s*=\s*/ <>
                  @cp_load <> @cp_source <> ~S|\s*\))|
  @cp_destructured ~S|(?:import\s*\{([^}]*)\}\s*from\s*| <>
                     @cp_source <>
                     ~S/|(?:const|let|var)\s*\{([^}]*)\}\s*=\s*/ <>
                     @cp_load <> @cp_source <> ~S|\s*\))|
  @doc false
  def child_process_bindings(content) do
    namespaces = captures(Regex.compile!(@cp_namespace), content)

    bindings =
      @cp_destructured
      |> Regex.compile!()
      |> captures(content)
      |> Enum.flat_map(&String.split(&1, ","))
      |> Enum.flat_map(fn entry ->
        case Regex.run(
               ~r/^\s*(exec|execSync|spawn|spawnSync|execFile|execFileSync)\s*(?:(?:as|:)\s*([A-Za-z_$][\w$]*))?\s*$/,
               entry
             ) do
          [_, name, local] -> [{name, local}]
          [_, name] -> [{name, name}]
          nil -> []
        end
      end)
      |> Enum.uniq()

    %{
      namespaces: namespaces,
      # exec/execSync run a shell whatever the arguments.
      execs: for({name, local} <- bindings, name in ["exec", "execSync"], do: local),
      # The spawn family does only with a `shell` option; the plain names
      # are always looked for, so only renamed ones are listed.
      spawns:
        for(
          {name, local} <- bindings,
          name not in ["exec", "execSync"],
          local != name,
          do: local
        )
    }
  end

  @doc false
  def pattern_for(%{bound_calls: :child_process} = rule, content) do
    %{namespaces: namespaces, execs: execs} = child_process_bindings(content)

    extra =
      Enum.flat_map(namespaces, fn ns ->
        e = Regex.escape(ns)

        [
          "(?<![\\w$.])" <> e <> "\\.exec(?:Sync)?\\s*\\(",
          "\\(\\s*0\\s*,\\s*" <> e <> "\\s*\\.\\s*exec(?:Sync)?\\s*\\)\\s*\\("
        ]
      end) ++
        Enum.map(execs, &("(?<![\\w$.])" <> Regex.escape(&1) <> "\\s*\\("))

    case extra do
      [] -> rule.pattern
      extra -> Regex.compile!(Enum.join([Regex.source(rule.pattern) | extra], "|"))
    end
  end

  def pattern_for(rule, _content), do: rule.pattern

  # Match offsets ([[{offset, length}]], as Regex.scan return: :index) of a
  # rule in `subject`. `content` is the unsuppressed file: a binding is read
  # there even when an inline directive blanked its line in `subject`.
  @doc false
  def rule_matches(%{bound_calls: :child_process} = rule, subject, content) do
    hits = Regex.scan(pattern_for(rule, content), subject, return: :index)

    # A call written in a string, template or comment is not a call.
    code =
      MapSet.new(
        Hypatia.Rules.JsCallScan.code_offsets(
          subject,
          Enum.map(hits, fn [{off, _} | _] -> off end)
        )
      )

    regex_hits = Enum.filter(hits, fn [{off, _} | _] -> MapSet.member?(code, off) end)

    shell_hits =
      subject
      |> Hypatia.Rules.JsCallScan.shell_option_calls(child_process_bindings(content).spawns)
      |> Enum.map(&[{&1, 1}])

    (regex_hits ++ shell_hits)
    |> Enum.uniq_by(fn [{off, _} | _] -> off end)
    |> Enum.sort_by(fn [{off, _} | _] -> off end)
  end

  def rule_matches(rule, subject, _content), do: Regex.scan(rule.pattern, subject, return: :index)

  defp captures(regex, content) do
    regex
    |> Regex.scan(content, capture: :all_but_first)
    |> List.flatten()
    |> Enum.reject(&(&1 == ""))
    |> Enum.uniq()
  end

  @doc "Scan JavaScript/TypeScript content for web security issues"
  def scan_web_security(content) do
    Enum.flat_map(@javascript_patterns, fn rule ->
      case rule_matches(rule, content, content) do
        [] ->
          []

        matches ->
          [
            %{
              rule: rule.id,
              severity: rule.severity,
              cwe: rule.cwe,
              description: rule.description,
              occurrences: length(matches)
            }
          ]
      end
    end)
  end

  @doc """
  Returns the list of JavaScript/TypeScript security patterns.
  """
  def javascript_patterns, do: @javascript_patterns

  @doc """
  Returns the list of Elixir/BEAM code safety patterns.
  """
  def elixir_patterns, do: @elixir_patterns

  @doc """
  Returns the list of shell script security patterns.
  """
  def shell_patterns, do: @shell_patterns
end
