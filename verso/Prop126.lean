import Mathlib.Tactic
import Mathlib.Topology.Algebra.InfiniteSum.Group

open scoped Classical

/-- The "r-shift" $A \oplus r$ from the slides: translate every point of `A` by `r`,
wrapping back into `[0,1)` modulo `1`. (Using `<` rather than the slide's `≤` at the
wraparound boundary so that the shift of a subset of `[0,1)` always lands back in
`[0,1)`, with no edge case at the single point where `a + r` lands exactly on `1`.) -/
noncomputable def shift (A : Set ℝ) (r : ℝ) : Set ℝ :=
  (fun a => if a + r < 1 then a + r else a + r - 1) '' A

/-- Two points of `[0,1)` are equivalent when they differ by a rational number. -/
def ratEquiv (x y : ℝ) : Prop := ∃ q : ℚ, x - y = q

theorem ratEquiv_equivalence : Equivalence ratEquiv where
  refl x := ⟨0, by simp⟩
  symm := by
    rintro x y ⟨q, hq⟩
    exact ⟨-q, by push_cast; linarith⟩
  trans := by
    rintro x y z ⟨q, hq⟩ ⟨q', hq'⟩
    exact ⟨q + q', by push_cast; linarith⟩

instance mySetoid : Setoid (Set.Ico (0:ℝ) 1) where
  r x y := ratEquiv (x : ℝ) (y : ℝ)
  iseqv := {
    refl := fun x => ratEquiv_equivalence.refl x
    symm := fun h => ratEquiv_equivalence.symm h
    trans := fun h1 h2 => ratEquiv_equivalence.trans h1 h2
  }

/-- One representative per equivalence class: the "Vitali set" `H`. -/
noncomputable def H : Set ℝ :=
  Set.range (fun c : Quotient mySetoid => ((Quotient.out c : Set.Ico (0:ℝ) 1) : ℝ))

theorem H_subset : H ⊆ Set.Ico (0:ℝ) 1 := by
  rintro _ ⟨c, rfl⟩
  exact (Quotient.out c : Set.Ico (0:ℝ) 1).2

/-- Two elements of `H` that are `ratEquiv`-related are equal: `H` has exactly one
representative per equivalence class. -/
theorem H_inj {h₁ h₂ : ℝ} (hh₁ : h₁ ∈ H) (hh₂ : h₂ ∈ H) (he : ratEquiv h₁ h₂) :
    h₁ = h₂ := by
  obtain ⟨c₁, rfl⟩ := hh₁
  obtain ⟨c₂, rfl⟩ := hh₂
  have hrel : (Quotient.out c₁ : Set.Ico (0:ℝ) 1) ≈ (Quotient.out c₂ : Set.Ico (0:ℝ) 1) := he
  have hc : c₁ = c₂ := by
    conv_lhs => rw [← Quotient.out_eq c₁]
    conv_rhs => rw [← Quotient.out_eq c₂]
    exact Quotient.sound hrel
  rw [hc]

/-- Every point of `H` is `ratEquiv` to every point in its own equivalence class;
in particular `x` is `ratEquiv` to the representative of `x`'s class. -/
theorem ratEquiv_out (x : ℝ) (hx : x ∈ Set.Ico (0:ℝ) 1) :
    ratEquiv ((Quotient.out (Quotient.mk mySetoid (⟨x, hx⟩ : Set.Ico (0:ℝ) 1))
      : Set.Ico (0:ℝ) 1) : ℝ) x := by
  have h2 : Quotient.mk mySetoid
      (Quotient.out (Quotient.mk mySetoid (⟨x, hx⟩ : Set.Ico (0:ℝ) 1)))
      = Quotient.mk mySetoid (⟨x, hx⟩ : Set.Ico (0:ℝ) 1) :=
    Quotient.out_eq _
  exact Quotient.exact h2

/-- The index set: rationals in `[0,1)`, used to range over the shifts of `H`. -/
abbrev Idx := {q : ℚ // 0 ≤ q ∧ q < 1}

noncomputable instance : Infinite Idx := by
  apply Infinite.of_injective (fun n : ℕ => (⟨1 / (n + 2), by positivity, by
    rw [div_lt_one (by positivity)]; linarith⟩ : Idx))
  intro m n hmn
  simp only [Subtype.mk.injEq] at hmn
  rw [one_div, one_div, inv_inj] at hmn
  have : (m : ℚ) = n := by linarith
  exact_mod_cast this

theorem shift_disjoint {q₁ q₂ : Idx} (h : q₁ ≠ q₂) :
    Disjoint (shift H (q₁ : ℝ)) (shift H (q₂ : ℝ)) := by
  rw [Set.disjoint_left]
  intro x hx1 hx2
  simp only [shift, Set.mem_image] at hx1 hx2
  obtain ⟨h₁, hh₁, he₁⟩ := hx1
  obtain ⟨h₂, hh₂, he₂⟩ := hx2
  have hcast : (q₁ : ℝ) ≠ (q₂ : ℝ) := fun heq => h (Subtype.ext (by exact_mod_cast heq))
  have hr1 : ratEquiv x h₁ := by
    split_ifs at he₁ with c1
    · exact ⟨q₁, by linarith⟩
    · exact ⟨(q₁ : ℚ) - 1, by push_cast; linarith⟩
  have hr2 : ratEquiv x h₂ := by
    split_ifs at he₂ with c2
    · exact ⟨q₂, by linarith⟩
    · exact ⟨(q₂ : ℚ) - 1, by push_cast; linarith⟩
  have heqh : h₁ = h₂ :=
    H_inj hh₁ hh₂ (ratEquiv_equivalence.trans (ratEquiv_equivalence.symm hr1) hr2)
  rw [heqh] at he₁
  by_cases c1 : h₂ + (q₁ : ℝ) < 1
  · by_cases c2 : h₂ + (q₂ : ℝ) < 1
    · rw [if_pos c1] at he₁; rw [if_pos c2] at he₂
      exact hcast (by linarith)
    · rw [if_pos c1] at he₁; rw [if_neg c2] at he₂
      have hq1r : (0:ℝ) ≤ (q₁:ℝ) := by exact_mod_cast q₁.2.1
      have hq2r : (q₂:ℝ) < 1 := by exact_mod_cast q₂.2.2
      linarith
  · by_cases c2 : h₂ + (q₂ : ℝ) < 1
    · rw [if_neg c1] at he₁; rw [if_pos c2] at he₂
      have hq2r : (0:ℝ) ≤ (q₂:ℝ) := by exact_mod_cast q₂.2.1
      have hq1r : (q₁:ℝ) < 1 := by exact_mod_cast q₁.2.2
      linarith
    · rw [if_neg c1] at he₁; rw [if_neg c2] at he₂
      exact hcast (by linarith)

theorem shift_cover : ⋃ q : Idx, shift H (q : ℝ) = Set.Ico (0:ℝ) 1 := by
  ext x
  simp only [Set.mem_iUnion, shift, Set.mem_image]
  constructor
  · rintro ⟨q, h, hh, he⟩
    obtain ⟨hb1, hb2⟩ := H_subset hh
    have hq1 : (0:ℝ) ≤ (q:ℝ) := by exact_mod_cast q.2.1
    have hq2 : (q:ℝ) < 1 := by exact_mod_cast q.2.2
    split_ifs at he with c
    · rw [← he]; exact ⟨by linarith, c⟩
    · rw [← he]; exact ⟨by linarith, by linarith⟩
  · intro hx
    set h : ℝ := ((Quotient.out (Quotient.mk mySetoid (⟨x, hx⟩ : Set.Ico (0:ℝ) 1))
      : Set.Ico (0:ℝ) 1) : ℝ) with hdef
    have hmemH : h ∈ H := ⟨Quotient.mk mySetoid (⟨x, hx⟩ : Set.Ico (0:ℝ) 1), rfl⟩
    have hequiv : ratEquiv h x := ratEquiv_out x hx
    obtain ⟨q0, hq0⟩ := hequiv
    obtain ⟨hb1, hb2⟩ := H_subset hmemH
    obtain ⟨hx1, hx2⟩ := hx
    by_cases hnn : (0:ℝ) ≤ x - h
    · -- q := -q0 : the real value of `-q0` is exactly `x - h`
      have hreal : ((-q0 : ℚ) : ℝ) = x - h := by push_cast; linarith
      have hqr0 : (0:ℝ) ≤ ((-q0 : ℚ) : ℝ) := by rw [hreal]; linarith
      have hqr1 : ((-q0 : ℚ) : ℝ) < 1 := by rw [hreal]; linarith
      have hq_0 : (0:ℚ) ≤ -q0 := by exact_mod_cast hqr0
      have hq_1 : (-q0 : ℚ) < 1 := by exact_mod_cast hqr1
      refine ⟨⟨-q0, hq_0, hq_1⟩, h, hmemH, ?_⟩
      show (if h + ((-q0 : ℚ) : ℝ) < 1 then h + ((-q0 : ℚ) : ℝ) else h + ((-q0 : ℚ) : ℝ) - 1) = x
      rw [if_pos (by rw [hreal]; linarith), hreal]
      ring
    · rw [not_le] at hnn
      -- q := -q0 + 1 : the real value of `-q0 + 1` is exactly `x - h + 1`
      have hreal : ((-q0 + 1 : ℚ) : ℝ) = x - h + 1 := by push_cast; linarith
      have hqr0 : (0:ℝ) ≤ ((-q0 + 1 : ℚ) : ℝ) := by rw [hreal]; linarith
      have hqr1 : ((-q0 + 1 : ℚ) : ℝ) < 1 := by rw [hreal]; linarith
      have hq_0 : (0:ℚ) ≤ -q0 + 1 := by exact_mod_cast hqr0
      have hq_1 : (-q0 + 1 : ℚ) < 1 := by exact_mod_cast hqr1
      refine ⟨⟨-q0 + 1, hq_0, hq_1⟩, h, hmemH, ?_⟩
      show (if h + ((-q0 + 1 : ℚ) : ℝ) < 1 then h + ((-q0 + 1 : ℚ) : ℝ)
            else h + ((-q0 + 1 : ℚ) : ℝ) - 1) = x
      rw [if_neg (by rw [hreal]; linarith), hreal]
      ring

/-- **Proposition 1.2.6.** There is no function `P` on subsets of `ℝ` that assigns the
usual length to intervals, is countably additive over arbitrary countable
disjoint families, and is invariant under the mod-1 shift `⊕`. -/
theorem not_exists_prob_measure (P : Set ℝ → ℝ)
    (h_interval : ∀ a b : ℝ, a ≤ b → P (Set.Ico a b) = b - a)
    (h_ctble_add : ∀ {ι : Type} [Countable ι] (A : ι → Set ℝ),
        Pairwise (Function.onFun Disjoint A) →
        HasSum (fun i => P (A i)) (P (⋃ i, A i)))
    (h_shift_inv : ∀ (A : Set ℝ) (r : ℝ), A ⊆ Set.Ico 0 1 → 0 ≤ r → r < 1 →
        P (shift A r) = P A) :
    False := by
  have hsum : HasSum (fun q : Idx => P (shift H (q : ℝ))) (P (⋃ q : Idx, shift H (q : ℝ))) := by
    apply h_ctble_add (ι := Idx)
    intro q₁ q₂ h
    exact shift_disjoint h
  rw [shift_cover] at hsum
  rw [h_interval 0 1 (by norm_num)] at hsum
  have heq : ∀ q : Idx, P (shift H (q : ℝ)) = P H := fun q =>
    h_shift_inv H q H_subset (by exact_mod_cast q.2.1) (by exact_mod_cast q.2.2)
  simp_rw [heq] at hsum
  have hPH : P H = 0 := (summable_const_iff (P H)).mp hsum.summable
  rw [hPH] at hsum
  simpa using hsum.unique hasSum_zero
