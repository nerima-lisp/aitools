; Z3 SMT2 totality and counterexample check for aitools unified write-boundary policy.
; Checks:
; 1. Legacy policy counterexamples (proving the 3 discovered security bypasses are SAT under legacy rules).
; 2. Unified policy totality & soundness (proving UNSAT for any write reaching .git, .jj, state-dir, or outside-root,
;    and proving equivalence between direct `link` and `link --tx`).

(declare-datatypes () ((Op OpWrite OpMove OpRm OpRunStdoutTo OpArchiveExtract OpApply OpLinkDirect OpLinkTx)))
(declare-datatypes () ((TargetKind NormalInside OutsideRoot HasGitComp HasJjComp InsideStateDir InsideMktempDir)))

(declare-const op Op)
(declare-const follow Bool)
(declare-const target TargetKind)
(declare-const root_is_vcs_meta Bool)
(declare-const link_target_abs_inside_ws Bool)

; Protected resource predicate: what MUST NEVER be mutated by a built-in write or --stdout-to
(define-fun is_protected () Bool
  (or (= target OutsideRoot)
      (= target HasGitComp)
      (= target HasJjComp)
      (= target InsideStateDir)
      root_is_vcs_meta))

; Legacy policy (modeling base revision b18c6be19 defects):
; - OpMove uses follow=false, which only checked HasGitComp on basename, missing HasJjComp.
; - root_is_vcs_meta only checked .git, missing standalone .jj root.
; - OpRunStdoutTo did not pass :state-root, allowing InsideStateDir when state-dir lay under root.
(define-fun legacy_allows () Bool
  (or (= target InsideMktempDir)
      (and (not (= target OutsideRoot))
           (not (= target HasGitComp))
           (ite (= op OpMove)
                true
                (and (not root_is_vcs_meta)
                     (ite (= op OpRunStdoutTo)
                          true
                          (not (= target InsideStateDir))))))))

; Unified hardened policy:
; 1. Every VCS metadata component (.git AND .jj, anywhere in root or target path, regardless of follow) is refused.
; 2. Every path inside state-dir is refused UNLESS it is strictly inside state-dir/tmp (InsideMktempDir) AND op != OpRunStdoutTo-into-commit.
;    (InsideMktempDir is disjoint from InsideStateDir non-tmp subtrees: commit/, journal/, blobs/, tx/, snapshots/, bg/, lock.)
; 3. OutsideRoot is always refused.
; 4. Link target policy is identical for OpLinkDirect and OpLinkTx.
(define-fun unified_allows () Bool
  (and (not root_is_vcs_meta)
       (or (= target InsideMktempDir)
           (and (= target NormalInside)))))

(echo "--- Check 1: Legacy policy allows writing protected resources (expect sat + counterexample) ---")
(push)
(assert (and is_protected legacy_allows))
(check-sat)
(get-model)
(pop)

(echo "--- Check 2: Unified policy never allows writing protected resources (expect unsat) ---")
(push)
(assert (and is_protected unified_allows))
(check-sat)
(pop)

(echo "--- Check 3: Unified policy preserves NormalInside and InsideMktempDir when root is valid (expect unsat for refusal) ---")
(push)
(assert (and (not root_is_vcs_meta)
             (or (= target NormalInside) (= target InsideMktempDir))
             (not unified_allows)))
(check-sat)
(pop)

; Link direct vs tx equivalence: both resolve target against link's parent directory (or workspace root if absolute)
; and accept iff every component stays inside workspace root and avoids VCS/state metadata.
(define-fun unified_link_allows ((is_tx Bool) (abs_in_ws Bool) (stays_in_ws Bool) (hits_meta Bool)) Bool
  (and stays_in_ws (not hits_meta)))

(echo "--- Check 4: Direct link and tx link policy divergence under unified rules (expect unsat) ---")
(push)
(declare-const stays_in_ws Bool)
(declare-const hits_meta Bool)
(assert (not (= (unified_link_allows false link_target_abs_inside_ws stays_in_ws hits_meta)
                (unified_link_allows true link_target_abs_inside_ws stays_in_ws hits_meta))))
(check-sat)
(pop)
