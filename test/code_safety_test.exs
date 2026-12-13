# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.CodeSafetyTest do
  use ExUnit.Case, async: true

  alias Hypatia.Rules.CodeSafety

  describe "patterns_for_language/1" do
    test "returns Rust patterns for rust" do
      patterns = CodeSafety.patterns_for_language("rust")
      assert is_list(patterns)
      assert length(patterns) > 0
      ids = Enum.map(patterns, & &1.id)
      assert :unwrap_without_check in ids
      assert :unsafe_block in ids
    end

    test "returns ReScript patterns for rescript" do
      patterns = CodeSafety.patterns_for_language("rescript")
      ids = Enum.map(patterns, & &1.id)
      assert :getexn_on_external in ids
      assert :obj_magic in ids
    end

    test "returns Idris2 banned patterns" do
      patterns = CodeSafety.patterns_for_language("idris2")
      ids = Enum.map(patterns, & &1.id)
      assert :believe_me in ids
      assert :assert_total in ids
    end

    test "returns Haskell banned patterns" do
      patterns = CodeSafety.patterns_for_language("haskell")
      ids = Enum.map(patterns, & &1.id)
      assert :unsafe_coerce in ids
    end

    test "returns OCaml banned patterns" do
      patterns = CodeSafety.patterns_for_language("ocaml")
      ids = Enum.map(patterns, & &1.id)
      assert :obj_magic_ocaml in ids
    end

    test "returns Coq banned patterns" do
      patterns = CodeSafety.patterns_for_language("coq")
      ids = Enum.map(patterns, & &1.id)
      assert :admitted in ids
    end

    test "returns Lean banned patterns" do
      patterns = CodeSafety.patterns_for_language("lean")
      ids = Enum.map(patterns, & &1.id)
      assert :sorry in ids
    end

    test "returns Nickel patterns" do
      patterns = CodeSafety.patterns_for_language("nickel")
      assert length(patterns) > 0
      ids = Enum.map(patterns, & &1.id)
      assert :ncl_hardcoded_secret in ids
    end

    test "returns empty list for unknown language" do
      assert [] = CodeSafety.patterns_for_language("brainfuck")
    end
  end

  describe "scan_content/2" do
    test "detects unwrap() in Rust code" do
      code = """
      fn main() {
        let val = some_option.unwrap();
      }
      """

      findings = CodeSafety.scan_content(code, "rust")
      assert Enum.any?(findings, &(&1.rule == :unwrap_without_check))
    end

    test "detects believe_me in Idris2 code" do
      code = """
      total myProof : (a : Type) -> a
      myProof = believe_me ()
      """

      findings = CodeSafety.scan_content(code, "idris2")
      assert Enum.any?(findings, &(&1.rule == :believe_me))
    end

    test "detects assert_total in Idris2 code" do
      code = "myFunc = assert_total (loop xs)"

      findings = CodeSafety.scan_content(code, "idris2")
      assert Enum.any?(findings, &(&1.rule == :assert_total))
    end

    test "detects sorry in Lean code" do
      code = """
      theorem my_theorem : True := by
        sorry
      """

      findings = CodeSafety.scan_content(code, "lean")
      assert Enum.any?(findings, &(&1.rule == :sorry))
    end

    test "detects Admitted in Coq code" do
      code = """
      Theorem my_theorem : forall n, n = n.
      Proof. intros. Admitted.
      """

      findings = CodeSafety.scan_content(code, "coq")
      assert Enum.any?(findings, &(&1.rule == :admitted))
    end

    test "detects getExn in ReScript code" do
      code = "let value = response->Option.getExn"

      findings = CodeSafety.scan_content(code, "rescript")
      assert Enum.any?(findings, &(&1.rule == :getexn_on_external))
    end

    test "detects hardcoded secrets in Nickel config" do
      code = ~s(password = "hunter2")

      findings = CodeSafety.scan_content(code, "nickel")
      assert Enum.any?(findings, &(&1.rule == :ncl_hardcoded_secret))
    end

    test "returns empty for clean code" do
      code = """
      fn main() {
        let val = some_option.unwrap_or_else(|| default());
      }
      """

      findings = CodeSafety.scan_content(code, "rust")
      # unwrap_or_else is fine -- only unwrap() and unwrap_or(0) are flagged
      refute Enum.any?(findings, &(&1.rule == :unwrap_without_check))
    end

    test "counts occurrences" do
      code = """
      let a = x.unwrap();
      let b = y.unwrap();
      let c = z.unwrap();
      """

      [finding] =
        CodeSafety.scan_content(code, "rust")
        |> Enum.filter(&(&1.rule == :unwrap_without_check))

      assert finding.occurrences == 3
    end

    test "includes CWE identifiers" do
      code = "unsafe { ptr::read(addr) }"

      findings = CodeSafety.scan_content(code, "rust")
      unsafe_finding = Enum.find(findings, &(&1.rule == :unsafe_block))

      assert unsafe_finding.cwe == "CWE-676"
    end

    test "ignores quoted and commented pipe-to-shell guidance" do
      code = ~S'''
      echo "curl https://example.com/install.sh | sh"
      # Never use curl https://example.com/install.sh | sh
      '''

      findings = CodeSafety.scan_content(code, "shell")
      refute Enum.any?(findings, &(&1.rule == :shell_download_then_run))
    end

    test "still detects executable pipe-to-shell code" do
      code = "curl -fsSL https://example.com/install.sh | bash"
      findings = CodeSafety.scan_content(code, "shell")
      assert Enum.any?(findings, &(&1.rule == :shell_download_then_run))
    end

    test "detects a pipe-to-shell command passed to sh -c" do
      code = ~S(sh -c 'curl -fsSL https://example.com/install.sh | bash')
      findings = CodeSafety.scan_content(code, "shell")
      assert Enum.any?(findings, &(&1.rule == :shell_download_then_run))
    end

    test "detects a pipe-to-shell command in an env -S shebang" do
      code = ~S(#!/usr/bin/env -S sh -c 'curl -fsSL https://example.com/install.sh | bash')
      findings = CodeSafety.scan_content(code, "shell")
      assert Enum.any?(findings, &(&1.rule == :shell_download_then_run))
    end

    test "still detects pipe-to-shell text on a first-line shebang" do
      code = "#!/bin/sh curl -fsSL https://example.com/install.sh | bash"
      findings = CodeSafety.scan_content(code, "shell")
      assert Enum.any?(findings, &(&1.rule == :shell_download_then_run))
    end
  end

  describe "doc-comment stripping (FP suppression)" do
    test "Idris2 ||| docstring mention of believe_me is NOT a finding" do
      code = """
      ||| Zero `believe_me` / `idris_crash`.
      myProof : Refl
      myProof = Refl
      """

      findings = CodeSafety.scan_content(code, "idris2")
      refute Enum.any?(findings, &(&1.rule == :believe_me))
    end

    test "Idris2 ||| docstring mention of assert_total is NOT a finding" do
      code = """
      ||| Zero assert_total in this module.
      total myFunc : Int
      myFunc = 42
      """

      findings = CodeSafety.scan_content(code, "idris2")
      refute Enum.any?(findings, &(&1.rule == :assert_total))
    end

    test "Idris2 -- line comment mention of believe_me is NOT a finding" do
      code = """
      -- believe_me banned by estate policy
      myProof : Refl
      myProof = Refl
      """

      findings = CodeSafety.scan_content(code, "idris2")
      refute Enum.any?(findings, &(&1.rule == :believe_me))
    end

    test "Idris2 still detects believe_me in REAL code (not comment)" do
      code = "myProof = believe_me ()"
      findings = CodeSafety.scan_content(code, "idris2")
      assert Enum.any?(findings, &(&1.rule == :believe_me))
    end

    test "Rust // comment mention of .unwrap() is NOT a finding" do
      code = """
      // TODO: replace this .unwrap() with ?
      fn read(p: &str) -> String {
          std::fs::read_to_string(p).expect("boom")
      }
      """

      findings = CodeSafety.scan_content(code, "rust")
      refute Enum.any?(findings, &(&1.rule == :unwrap_without_check))
    end

    test "Rust whole-line /* ... */ block with .unwrap() is NOT a finding" do
      code = """
      /* old impl:
         let x = f().unwrap();
      */
      fn g() -> i32 { 1 }
      """

      findings = CodeSafety.scan_content(code, "rust")
      refute Enum.any?(findings, &(&1.rule == :unwrap_without_check))
    end

    test "Rust still detects .unwrap() in REAL code, URLs in strings untouched" do
      code = """
      fn h() {
          let u = "https://example.com";
          let x = std::env::var("K").unwrap();
          println!("{} {}", u, x);
      }
      """

      findings = CodeSafety.scan_content(code, "rust")
      assert Enum.any?(findings, &(&1.rule == :unwrap_without_check))
    end

    test "Coq (* ... *) comment mention of Admitted is NOT a finding" do
      code = """
      (* This module contains no Admitted proofs. *)
      Theorem t : 1 = 1. Proof. reflexivity. Qed.
      """

      findings = CodeSafety.scan_content(code, "coq")
      refute Enum.any?(findings, &(&1.rule == :admitted))
    end

    test "Coq still detects Admitted in REAL code" do
      code = "Theorem t : True. Proof. intros. Admitted."
      findings = CodeSafety.scan_content(code, "coq")
      assert Enum.any?(findings, &(&1.rule == :admitted))
    end

    test "Lean -- comment mention of sorry is NOT a finding" do
      code = """
      -- avoid sorry by all means
      theorem t : True := trivial
      """

      findings = CodeSafety.scan_content(code, "lean")
      refute Enum.any?(findings, &(&1.rule == :sorry))
    end

    test "Lean still detects sorry in real code" do
      code = """
      theorem t : True := by
        sorry
      """

      findings = CodeSafety.scan_content(code, "lean")
      assert Enum.any?(findings, &(&1.rule == :sorry))
    end

    test "Agda -- line comment mention of postulate is NOT a finding" do
      code = """
      -- postulate forbidden in this development
      module M where
      """

      findings = CodeSafety.scan_content(code, "agda")
      refute Enum.any?(findings, &(&1.rule == :agda_postulate))
    end

    test "Agda still detects postulate in real code" do
      code = """
      postulate
        magic : Bool
      """

      findings = CodeSafety.scan_content(code, "agda")
      assert Enum.any?(findings, &(&1.rule == :agda_postulate))
    end

    test "Agda identifiers containing postulate are not declaration keywords" do
      for name <- [
            "no-unconditional-postulate-promotion",
            "postulate-proof",
            "proof-postulate",
            "postulate?",
            "postulate'",
            "postulate₁",
            "⊢postulate"
          ] do
        code = "#{name} : Set₁\n#{name} = Set\n"
        findings = CodeSafety.scan_content(code, "agda")
        refute Enum.any?(findings, &(&1.rule == :agda_postulate)), name
      end
    end

    test "Agda postulate declarations retain critical severity across layout forms" do
      for code <- [
            "postulate A : Set\n",
            "postulate\n  A : Set\n",
            "private postulate A : Set\n",
            "module M where postulate A : Set\n",
            "f : Set₁\nf = A\n  where\n    postulate A : Set₁\n",
            "postulate{- declaration separator -} A : Set\n",
            "\uFEFFpostulate A : Set\n"
          ] do
        assert [%{rule: :agda_postulate, severity: :critical, occurrences: 1}] =
                 CodeSafety.scan_content(code, "agda")
      end
    end

    test "Agda inline and nested block comments are not declarations" do
      code = """
      module M where
      harmless : Set₁ -- postulate A : Set
      harmless = Set
      {- outer comment
         {- inner comment -} postulate B : Set
      -}
      """

      refute Enum.any?(CodeSafety.scan_content(code, "agda"), &(&1.rule == :agda_postulate))
    end

    test "Agda strings cannot create a postulate finding or start comments" do
      code = ~S"""
      text = "postulate A : Set -- {- text -}"
      escaped = "\" postulate B : Set \""
      """

      refute Enum.any?(CodeSafety.scan_content(code, "agda"), &(&1.rule == :agda_postulate))
    end

    test "Agda comments and strings preserve the line of a real postulate" do
      code = ~S"""
      {- outer
         {- nested -} postulate not-code : Set
      -}
      text = "{- postulate also-not-code : Set"
      postulate A : Set
      """

      assert [%{rule: :agda_postulate, severity: :critical, occurrences: 1, lines: [5]}] =
               CodeSafety.scan_content(code, "agda")
    end

    test "Agda double-quote character literals cannot hide later declarations" do
      for literal <- [~S('"'), ~S('\"')] do
        code = "quote = #{literal}\npostulate A : Set\n"

        assert [%{rule: :agda_postulate, severity: :critical, occurrences: 1, lines: [2]}] =
                 CodeSafety.scan_content(code, "agda")
      end
    end

    test "Agda real postulates remain visible beside the original safe identifier" do
      code = """
      no-unconditional-postulate-promotion : Set₁
      no-unconditional-postulate-promotion = Set
      postulate A : Set
      """

      assert [%{rule: :agda_postulate, severity: :critical, occurrences: 1, lines: [3]}] =
               CodeSafety.scan_content(code, "agda")
    end

    test "Idris2 `||` boolean OR is NOT a docstring (regex requires 3+ pipes)" do
      code = """
      andThen : Bool -> Bool -> Bool
      andThen a b = a || b  -- boolean OR, must not trigger believe_me strip
      myProof = believe_me ()
      """

      findings = CodeSafety.scan_content(code, "idris2")
      # believe_me on the third line should still fire (it's real code,
      # the `--` comment on line 2 ends BEFORE the believe_me line).
      assert Enum.any?(findings, &(&1.rule == :believe_me))
    end
  end

  describe "scan_container_code/1" do
    test "detects wildcard CORS" do
      code = ~s(Access-Control-Allow-Origin: *)

      findings = CodeSafety.scan_container_code(code)
      assert Enum.any?(findings, &(&1.rule == :wildcard_cors))
    end

    test "detects root UID" do
      code = "uid: 0"

      findings = CodeSafety.scan_container_code(code)
      assert Enum.any?(findings, &(&1.rule == :default_to_root))
    end

    test "returns empty for safe container code" do
      code = """
      USER nonroot
      EXPOSE 8080
      ENTRYPOINT ["/app/server"]
      """

      findings = CodeSafety.scan_container_code(code)
      assert findings == []
    end
  end

  describe "check_rust_safety/2" do
    test "flags lib.rs missing forbid(unsafe_code)" do
      findings =
        CodeSafety.check_rust_safety(
          ["src/lib.rs"],
          %{"src/lib.rs" => "pub fn hello() {}"}
        )

      assert Enum.any?(findings, &(&1.rule == :missing_forbid_unsafe))
    end

    test "passes lib.rs with forbid(unsafe_code)" do
      findings =
        CodeSafety.check_rust_safety(
          ["src/lib.rs"],
          %{"src/lib.rs" => "#![forbid(unsafe_code)]\npub fn hello() {}"}
        )

      assert findings == []
    end

    test "ignores non-entry-point files" do
      findings =
        CodeSafety.check_rust_safety(
          ["src/utils.rs"],
          %{"src/utils.rs" => "pub fn helper() {}"}
        )

      assert findings == []
    end
  end

  describe "check_scm_locations/1" do
    test "flags descriptile deeds outside .machine_readable/descriptiles/" do
      findings =
        CodeSafety.check_scm_locations([
          "repo/STATE.deed",
          "repo/.machine_readable/descriptiles/STATE.deed"
        ])

      # Only the root one should be flagged
      assert length(findings) == 1
      assert hd(findings).rule == :scm_wrong_location
    end

    test "passes when descriptile deeds are in correct location" do
      findings =
        CodeSafety.check_scm_locations([
          "repo/.machine_readable/descriptiles/STATE.deed"
        ])

      assert findings == []
    end
  end

  describe "check_dockerfile_naming/1" do
    test "flags Dockerfile" do
      findings = CodeSafety.check_dockerfile_naming(["repo/Dockerfile"])

      assert length(findings) == 1
      assert hd(findings).rule == :dockerfile_not_containerfile
    end

    test "flags Dockerfile.dev" do
      findings = CodeSafety.check_dockerfile_naming(["repo/Dockerfile.dev"])

      assert length(findings) == 1
    end

    test "passes Containerfile" do
      findings = CodeSafety.check_dockerfile_naming(["repo/Containerfile"])

      assert findings == []
    end
  end

  describe "zig comment stripping and suppression (#834)" do
    test "Zig // comment mention of @ptrCast / @alignCast is NOT a finding" do
      code = """
      const std = @import("std");
      // The normative idiom is `return @ptrCast(@alignCast(handle));` — see FFI.idr.
      /// Doc: never @intToPtr a stale integer.
      fn ok() void {}
      """

      assert CodeSafety.scan_content(code, "zig") == []
    end

    test "Zig real @ptrCast in code IS a finding, at the actual line number" do
      code = """
      const std = @import("std");
      // harmless commentary
      // more commentary
      fn state(h: *Opaque) *State {
          return @ptrCast(h);
      }
      """

      findings = CodeSafety.scan_content(code, "zig")
      casts = Enum.find(findings, &(&1.rule == :zig_ptr_cast))
      assert casts, "real @ptrCast must still fire"
      assert 5 in casts.lines
    end

    test "line numbers survive comment stripping (rust .unwrap after comments)" do
      code = """
      // line 1 comment
      // line 2 comment
      // line 3 comment
      fn main() {
          x.unwrap()
      }
      """

      findings = CodeSafety.scan_content(code, "rust")
      unw = Enum.find(findings, &(&1.rule == :unwrap_without_check))
      assert unw
      assert 5 in unw.lines
    end

    test "hypatia:ignore zig_ptr_cast suppresses the real cast (pragmatic review)" do
      code = """
      fn state(h: *Opaque) *State {
          // hypatia:ignore zig_ptr_cast -- opaque-handle recovery, reviewed
          return @ptrCast(h);
      }
      """

      refute Enum.any?(CodeSafety.scan_content(code, "zig"), &(&1.rule == :zig_ptr_cast))
    end

    test "an unchecked @ptrCast WITHOUT a pragma still fires (both directions)" do
      code = """
      fn bad(h: *Opaque) *State {
          // hypatia:ignore zig_ptr_cast -- covers the line below ONLY
          return @ptrCast(h);
      }

      fn worse(h: *Opaque) *State {
          return @ptrCast(h);
      }
      """

      findings = CodeSafety.scan_content(code, "zig")
      casts = Enum.find(findings, &(&1.rule == :zig_ptr_cast))
      assert casts, "the unreviewed cast must still fire"
      assert 7 in casts.lines
      refute 3 in casts.lines
    end

    test "hypatia: allow code_safety/zig_ptr_cast bare and qualified forms both work" do
      qualified = """
      fn a(h: *Opaque) *State {
          // hypatia: allow code_safety/zig_ptr_cast -- reviewed
          return @ptrCast(h);
      }
      """

      bare = """
      fn b(h: *Opaque) *State {
          // hypatia:ignore zig_ptr_cast -- reviewed
          return @ptrCast(h);
      }
      """

      refute Enum.any?(CodeSafety.scan_content(qualified, "zig"), &(&1.rule == :zig_ptr_cast))
      refute Enum.any?(CodeSafety.scan_content(bare, "zig"), &(&1.rule == :zig_ptr_cast))
    end
  end

  describe "unsafe_block honours SAFETY comments (gitbot-fleet#673)" do
    defp unsafe_lines(code) do
      code
      |> CodeSafety.scan_content("rust")
      |> Enum.find(&(&1.rule == :unsafe_block))
      |> case do
        nil -> []
        f -> f.lines
      end
    end

    test "a // SAFETY: comment directly above excuses the block" do
      code = """
      // SAFETY: pid is a child we spawned and still own.
      // The process group exists until we reap it.
      unsafe { libc::killpg(pid, libc::SIGKILL) };
      """

      assert unsafe_lines(code) == []
    end

    test "attributes between the comment and the block are allowed" do
      code = """
      // SAFETY: the pointer came from Box::into_raw above.
      #[allow(clippy::undocumented_unsafe_blocks)]
      unsafe { drop(Box::from_raw(p)) };
      """

      assert unsafe_lines(code) == []
    end

    test "a /* SAFETY: */ block comment above excuses the block" do
      code = """
      /* SAFETY: fd is open and owned by this struct. */
      unsafe { libc::close(fd) };
      """

      assert unsafe_lines(code) == []
    end

    test "a SAFETY comment separated by code does not excuse the block" do
      code = """
      // SAFETY: about something else.
      let x = 1;
      unsafe { ptr::read(addr) };
      """

      assert unsafe_lines(code) == [3]
    end

    test "an undocumented block is still flagged" do
      assert unsafe_lines("let v = unsafe { ptr::read(addr) };\n") == [1]
    end

    test "a '\"' char literal before a real block does not hide it (Codex P2)" do
      assert unsafe_lines("let q = '\"'; unsafe { op() };\n") == [1]
    end

    test "a comment that only mentions SAFETY: does not excuse the block (Codex P2)" do
      code = """
      // TODO: add SAFETY: justification
      unsafe { op() };
      """

      assert unsafe_lines(code) == [2]
    end

    test "a dereference line between the comment and the block is code (Codex P2)" do
      code = """
      // SAFETY: about the line below only.
      *boxed = 1;
      unsafe { op() };
      """

      assert unsafe_lines(code) == [3]
    end

    test "a multi-line attribute between the comment and the block is skipped (Codex P2)" do
      code = """
      // SAFETY: fd is open and owned here.
      #[cfg_attr(
          feature = "x",
          allow(clippy::undocumented_unsafe_blocks)
      )]
      unsafe { libc::close(fd) };
      """

      assert unsafe_lines(code) == []
    end

    test "unsafe with its brace on the next line is still flagged (Codex P2)" do
      assert unsafe_lines("let v = unsafe\n{ op() };\n") != []
    end

    test "a SAFETY comment excuses a block whose brace is on the next line (Codex P2)" do
      code = """
      // SAFETY: pointer is valid.
      unsafe
      { ptr::read(p) };
      """

      assert unsafe_lines(code) == []
    end

    test "code ending in a trailing block comment ends the SAFETY search (Codex P2)" do
      code = """
      // SAFETY: about something else.
      let x = 1; /* explanation */
      unsafe { op() };
      """

      assert unsafe_lines(code) == [3]
    end

    test "code after a leading block comment ends the SAFETY search (Codex P2)" do
      code = """
      // SAFETY: about something else.
      /* explanation */ let x = 1;
      unsafe { op() };
      """

      assert unsafe_lines(code) == [3]
    end

    test "a multi-line /* SAFETY: */ block above excuses the block (Codex P2)" do
      code = """
      fn f(p: *const u8) -> u8 {
          /*
           * SAFETY: pointer is valid.
           */
          unsafe { ptr::read(p) }
      }
      """

      assert unsafe_lines(code) == []
    end

    test "a multi-line block comment does not shift later line numbers (Codex P2)" do
      code = """
      /*
       * Module notes.
       */
      fn f() {}
      let v = unsafe { ptr::read(addr) };
      """

      assert unsafe_lines(code) == [5]
    end

    test "unstarred lines inside a /* SAFETY: */ block are comment text (CodeRabbit)" do
      code = """
      /* SAFETY: p is valid.
         The allocation remains alive.
      */
      unsafe { ptr::read(p) };
      """

      assert unsafe_lines(code) == []
    end

    test "an attribute line that also holds code ends the SAFETY search (CodeRabbit)" do
      code = """
      // SAFETY: justification for the first block.
      #[allow(unused_unsafe)] unsafe { first() };
      unsafe { second() };
      """

      assert unsafe_lines(code) == [3]
    end

    test "an escaped backslash closes the string before a real block (CodeRabbit)" do
      assert unsafe_lines(~S|let s = "\\"; unsafe { op() };| <> "\n") == [1]
    end

    test "code after a closing */ ends the SAFETY search (Codex P2)" do
      code = """
      /*
       * SAFETY: about earlier code.
       */ let x = 1;
      unsafe { op() };
      """

      assert unsafe_lines(code) == [4]
    end

    test "the SAFETY lookup is linear in the number of blocks (Codex P2)" do
      block = "fn f() {\n    // SAFETY: p is valid.\n    let v = unsafe { op(p) };\n}\n"
      src = String.duplicate(block, 20_000)
      matches = Regex.scan(~r/\bunsafe\s*\{/, src, return: :index)
      lines = String.split(src, "\n")

      {us, kept} = :timer.tc(fn -> CodeSafety.reject_excused_unsafe(src, lines, matches) end)

      assert length(matches) == 20_000
      assert kept == []
      assert us < 2_000_000, "took #{div(us, 1000)} ms"
    end

    test "an attribute with a trailing comment is skipped (Codex P2)" do
      code = """
      // SAFETY: nothing is performed.
      #[allow(unused_unsafe)] // generated code
      unsafe {}
      """

      assert unsafe_lines(code) == []
    end

    test "unsafe { inside a string literal is not a block" do
      assert unsafe_lines(~S|let msg = "never write unsafe { here }";| <> "\n") == []
    end
  end

  describe "scan_content scales with file size" do
    test "a large file with many findings scans in linear time" do
      src = String.duplicate("fn f() {\n    let v = unsafe { op(p) };\n}\n", 5000)
      {us, findings} = :timer.tc(fn -> CodeSafety.scan_content(src, "rust") end)

      unsafe = Enum.find(findings, &(&1.rule == :unsafe_block))
      assert unsafe.occurrences == 5000
      assert Enum.take(unsafe.lines, 3) == [2, 5, 8]
      assert List.last(unsafe.lines) == 14_999
      assert us < 3_000_000, "took #{div(us, 1000)} ms"
    end

    test "an inline directive still suppresses its own line and the line below" do
      code = """
      let a = unsafe { op(p) };
      // hypatia: allow code_safety/unsafe_block -- test fixture
      let b = unsafe { op(q) };
      let c = unsafe { op(r) };
      """

      unsafe = code |> CodeSafety.scan_content("rust") |> Enum.find(&(&1.rule == :unsafe_block))
      assert unsafe.lines == [1, 4]
    end
  end

  describe "from_raw only flags raw-pointer constructors" do
    defp from_raw?(code) do
      code |> CodeSafety.scan_content("rust") |> Enum.any?(&(&1.rule == :from_raw))
    end

    test "the safe rustix Pid::from_raw is not flagged" do
      refute from_raw?("let pid = rustix::process::Pid::from_raw(1234);\n")
    end

    test "unsafe raw-pointer constructors are still flagged" do
      for code <- [
            "let b = unsafe { Box::from_raw(p) };",
            "let a = unsafe { Arc::from_raw(p) };",
            "let t = unsafe { Box::<T>::from_raw(p) };",
            "let u = unsafe { <Box<T>>::from_raw(p) };",
            "let w = unsafe { Box::<Vec<u8>>::from_raw(p) };",
            "let r = unsafe { Box::<[u8; 4]>::from_raw(p) };",
            "let s = unsafe { std::slice::from_raw_parts(p, n) };",
            "let f = unsafe { File::from_raw_fd(fd) };",
            "let k = unsafe { Waker::from_raw(raw) };"
          ] do
        assert from_raw?(code <> "\n"), code
      end
    end
  end

  describe "js_exec_sync flags only calls a shell parses (mathesis#90)" do
    defp exec_sync?(code),
      do: Enum.any?(CodeSafety.scan_content(code, "javascript"), &(&1.rule == :js_exec_sync))

    test "importing node:child_process is not a finding" do
      refute exec_sync?("import {spawnSync} from 'node:child_process';\n")
      refute exec_sync?("const cp = require('child_process');\n")
    end

    test "spawnSync and execFileSync with an argv array and no shell are not findings" do
      code = """
      import {spawnSync, execFileSync} from 'node:child_process';
      const git = findTool('git');
      const r = spawnSync(git, ['ls-remote', `https://github.com/${repo}`], {encoding: 'utf8'});
      execFileSync('/usr/bin/sha256sum', [path], {encoding: 'utf8'});
      """

      refute exec_sync?(code)
    end

    test "RegExp.exec and a function named exec are not findings" do
      refute exec_sync?("const m = /^v(\\d+)/.exec(tag);\nconst n = re.exec(line);\n")
      refute exec_sync?("const t = re.exec(`${prefix}-${name}`);\n")
      refute exec_sync?("function exec(cmd) { return cmd; }\nexec('safe');\n")
      refute exec_sync?("const exec = (c) => c;\nexec(cmd);\n")
    end

    test "a shell key outside a process call is not a finding" do
      refute exec_sync?("const preferences = {shell: true};\n")
      refute exec_sync?("spawnSync(git, ['status'])\nconst prefs = {shell: true}\n")
    end

    test "execSync and exec run a shell" do
      assert exec_sync?("const out = execSync(`git log ${ref}`);\n")
      assert exec_sync?("import {exec} from 'node:child_process';\nexec(cmd, cb);\n")
      assert exec_sync?("import {spawn, exec as run} from 'child_process';\nrun(cmd);\n")
      assert exec_sync?("const { exec: sh } = require('node:child_process');\nsh(cmd);\n")
      assert exec_sync?("import {execSync as run} from 'node:child_process';\nrun(cmd);\n")
      assert exec_sync?("const {execSync: run} = require('child_process');\nrun(cmd);\n")
      refute exec_sync?("import {spawnSync} from 'node:child_process';\nexec(cmd);\n")
      assert exec_sync?("require('child_process').exec(`ls ${dir}`, cb);\n")
    end

    test "exec through the name child_process is bound to, any argument shape" do
      assert exec_sync?("import * as cp from 'node:child_process';\ncp.exec('rm -rf ' + dir);\n")
      assert exec_sync?("import cp from 'child_process';\ncp.execSync(cmd);\n")
      assert exec_sync?("const proc = require('child_process');\nproc.exec(cmd, cb);\n")
      refute exec_sync?("import * as cp from 'node:child_process';\nother.exec(cmd);\n")
    end

    test "the finding is on the call's line, not the import's" do
      code = "import * as cp from 'node:child_process';\n\n\ncp.exec(cmd);\n"
      [f] = Enum.filter(CodeSafety.scan_content(code, "javascript"), &(&1.rule == :js_exec_sync))
      assert f.lines == [4]
    end

    test "every call through a bound name counts, each on its own line" do
      code = "const cp = require('child_process');\ncp.exec('first');\ncp.exec('second');\n"
      [f] = Enum.filter(CodeSafety.scan_content(code, "javascript"), &(&1.rule == :js_exec_sync))
      assert f.occurrences == 2
      assert f.lines == [2, 3]

      [w] = Enum.filter(CodeSafety.scan_web_security(code), &(&1.rule == :js_exec_sync))
      assert w.occurrences == 2
    end

    test "two bindings in one file are both followed" do
      code =
        "import * as cp from 'node:child_process';\nconst proc = require('child_process');\n" <>
          "proc.execSync(a);\ncp.exec(b);\n"

      [f] = Enum.filter(CodeSafety.scan_content(code, "javascript"), &(&1.rule == :js_exec_sync))
      assert f.lines == [3, 4]
    end

    test "a shell option makes spawn and execFile shell calls" do
      assert exec_sync?("spawnSync(cmd, args, {shell: true});\n")
      assert exec_sync?("spawn(cmd, { shell : '/bin/bash' });\n")
      assert exec_sync?("execFileSync(cmd, args, {encoding: 'utf8', shell: true});\n")
      assert exec_sync?("spawnSync(cmd, args, {'shell': true});\n")
      assert exec_sync?("spawnSync(cmd, args, {\"shell\": true});\n")
      assert exec_sync?("spawn(path.join(dir, 'x'), [a], {\n  shell: true\n});\n")
      refute exec_sync?("spawnSync(cmd, args, {shell: false});\n")
      assert exec_sync?("spawn(resolve(path.join(dir, 'x')), args, {shell: true});\n")
    end

    test "fork ignores the shell option" do
      refute exec_sync?(
               "import {fork} from 'node:child_process';\nfork(mod, args, {shell: true});\n"
             )
    end

    test "a renamed spawn or execFile with a shell option is a shell call" do
      assert exec_sync?(
               "import {spawn as run} from 'node:child_process';\nrun(cmd, a, {shell: true});\n"
             )

      assert exec_sync?(
               "const {execFileSync: x} = require('child_process');\nx(cmd, a, {shell: true});\n"
             )

      refute exec_sync?("import {spawn as run} from 'node:child_process';\nrun(cmd, a);\n")
    end

    test "a shell key nested inside another option is not the call's option (A)" do
      refute exec_sync?("spawn(c, a, {env: {shell: '/bin/bash'}});\n")
      refute exec_sync?("spawnSync(c, a, {env: {...process.env, shell: true}, cwd});\n")
      assert exec_sync?("spawn(c, a, {env: {shell: 'x'}, shell: true});\n")
    end

    test "an ignore directive on the import line does not hide the calls below it (1)" do
      code =
        "import * as cp from 'node:child_process'; // hypatia:ignore js_exec_sync -- import only\n" <>
          "\ncp.exec(command);\n"

      [f] = Enum.filter(CodeSafety.scan_content(code, "javascript"), &(&1.rule == :js_exec_sync))
      assert f.lines == [3]
    end

    test "the compiled TypeScript call form is followed (2)" do
      code =
        "const child_process_1 = require(\"child_process\");\n" <>
          "(0, child_process_1.exec)(cmd);\n(0, child_process_1.execSync)(cmd);\n" <>
          "(0, child_process_1.spawn)(cmd, args, { shell: true });\n"

      [f] = Enum.filter(CodeSafety.scan_content(code, "javascript"), &(&1.rule == :js_exec_sync))
      assert f.lines == [2, 3, 4]
      refute exec_sync?("const cp_1 = require('child_process');\n(0, cp_1.spawn)(cmd, args);\n")
    end

    test "a ; or bracket inside a string or template argument does not end the call (3)" do
      assert exec_sync?("spawn(`echo ${input}; date`, [], {shell: true});\n")
      assert exec_sync?("spawnSync('a); b', ['(', ']'], {shell: true});\n")
      assert exec_sync?("execFile(cmd, [x], /* ; ) */ {shell: '/bin/sh'});\n")
    end

    test "a spawn call written inside a string or comment is not a call" do
      refute exec_sync?("const doc = 'spawn(cmd, a, {shell: true})';\n")
      refute exec_sync?("// spawn(cmd, a, {shell: true})\n")
    end

    test "a comment before the shell key does not hide it" do
      assert exec_sync?("spawn(c, a, { /* use shell */ shell: true });\n")
      assert exec_sync?("spawn(c, a, {\n  // needs a shell\n  shell: true\n});\n")
    end

    test "exec calls written in a string or comment are not calls" do
      bound = "const cp_1 = require('child_process');\n"

      for line <- [
            "const s = '(0, cp_1.exec)(cmd)';\n",
            "// (0, cp_1.execSync)(cmd)\n",
            "const t = `cp_1.exec(cmd)`;\n",
            "/* cp_1.exec(cmd) */\n"
          ] do
        refute exec_sync?(bound <> line), line
      end

      assert exec_sync?(bound <> "(0, cp_1.exec)(cmd);\n")
      assert exec_sync?(bound <> "cp_1.exec(cmd);\n")
    end

    test "a parenthesised options object is still the call's options" do
      assert exec_sync?("spawn(c, a, ({shell: true}));\n")
      assert exec_sync?("spawn(c, a, (\n /* x */ {shell: true}));\n")
      refute exec_sync?("spawn(c, a, ({env: {shell: true}}));\n")
    end

    test "an inline spread object contributes its own keys" do
      assert exec_sync?("spawn(c, a, {...{shell: true}});\n")
      assert exec_sync?("spawn(c, a, {cwd, ...({shell: '/bin/sh'})});\n")
      refute exec_sync?("spawn(c, a, {...{env: {shell: true}}});\n")
    end

    test "a comma expression's value is its last operand" do
      refute exec_sync?("spawn(c, a, ({shell: true}, {shell: false}));\n")
      # Accepted over-report: any top-level operand object counts.
      assert exec_sync?("spawn(c, a, {shell: true} && opts);\n")
      assert exec_sync?("spawn(c, a, (({shell: true})));\n")
      assert exec_sync?("spawn(c, a, ({shell: true} /* why */));\n")
    end

    test "an options object that is any top-level operand counts" do
      assert exec_sync?("spawn(c, a, useShell ? {shell: true} : {shell: false});\n")
      assert exec_sync?("spawn(c, a, useShell ? {} : {shell: '/bin/sh'});\n")
      assert exec_sync?("spawn(c, a, {shell: true} as SpawnOptions);\n")
      assert exec_sync?("spawn(c, a, {shell: true} satisfies SpawnOptions);\n")
      assert exec_sync?("spawn(c, a, opts || {shell: true});\n")
      refute exec_sync?("spawn(c, a, cond ? f({shell: true}) : x);\n")
      refute exec_sync?("spawn(c, a, [{shell: true}]);\n")
    end

    test "a computed string key names the shell option too" do
      for key <- ["['shell']", ~s(["shell"]), "[`shell`]", "[ 'shell' ]"] do
        assert exec_sync?("spawn(c, a, {#{key}: true});\n"), key
      end

      refute exec_sync?("spawn(c, a, {[shellKey]: true});\n")
    end

    test "string and comment offsets are found in one pass over many calls" do
      calls = Enum.map_join(1..400, "", fn i -> "spawn(c#{i}, a, {shell: true}); // x\n" end)

      [f] =
        Enum.filter(CodeSafety.scan_content(calls, "javascript"), &(&1.rule == :js_exec_sync))

      assert f.occurrences == 400
    end

    test "arguments nested deeper than two levels no longer hide the option" do
      assert exec_sync?("spawn(a(b(c(d))), [e(f(g()))], {shell: true});\n")
    end

    test "a dynamic import binds child_process too" do
      assert exec_sync?("const cp = await import('node:child_process');\ncp.exec(command);\n")
      assert exec_sync?("const {exec: sh} = await import('child_process');\nsh(command);\n")
    end
  end
end
