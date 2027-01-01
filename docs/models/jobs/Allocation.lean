import Std

def grant (free upper lower share : Nat) := min free (min upper (max lower share))

theorem bounds (free upper lower share : Nat) (a : lower ≤ free) (b : lower ≤ upper) :
    lower ≤ grant free upper lower share ∧ grant free upper lower share ≤ upper ∧
    grant free upper lower share ≤ free := by
  unfold grant
  omega

theorem capacity (pool used k : Nat) (a : used ≤ pool) (b : k ≤ pool - used) :
    used + k ≤ pool := by omega

theorem first_only (head rest : Nat) (a : head < rest) (oldest : ∀ j : Nat, j < rest → j ≠ head) : False :=
  oldest head a rfl

inductive Phase where
  | queued | held | running | stopping | unknown | done
  deriving DecidableEq

def next (a b : Phase) : Prop :=
  match a with
  | .queued => b = .held ∨ b = .done
  | .held => b = .running ∨ b = .unknown ∨ b = .done
  | .running => b = .stopping ∨ b = .unknown ∨ b = .done
  | .stopping => b = .unknown ∨ b = .done
  | .unknown => b = .done
  | .done => False

def rank : Phase → Nat
  | .queued => 5
  | .held => 4
  | .running => 3
  | .stopping => 2
  | .unknown => 1
  | .done => 0

theorem advances (a b : Phase) (h : next a b) : rank b < rank a := by
  cases a <;> cases b <;> simp [next,rank] at *

theorem terminal (b : Phase) : ¬ next .done b := by simp [next]
