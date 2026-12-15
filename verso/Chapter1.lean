-- Don't use a module for the slides yet: a missing `import all` leads to docstrings
-- not showing up in hovers.

import VersoSlides
import Mathlib.Tactic
import Mathlib.Topology.Algebra.InfiniteSum.Group

open VersoSlides

#doc (Slides) "STAT 7200 — Chapter 1: The Need for Measure Theory" =>

# STAT 7200

Chapter 1: The Need for Measure Theory

Taylor R. Brown

# Source

Based on Jeffrey Rosenthal, *A First Look at Rigorous Probability Theory*, Section 1.

# What is a "Reasonable" Probability Measure?
%%%
vertical := true
%%%

- *Uniform Measure over $`[0,1]`.* Let $`X\sim Unif ([0,1])`, a uniform measure over $`[0,1]`. Then one question is, for any subset $`A\subseteq [0,1]`, can we define the probability $`P(A)=P(X\in A)`?

## What is a "Reasonable" Probability Measure?

- First, as $`[0,1]` contains all outcomes, we expect $`P([0,1])=1`.
- Second, as the word "uniform" suggests, each $`x` has an "equal chance" to be a realization of $`X`. We would then conclude the probability that $`X` equals any particular number is $`0`.

## What is a "Reasonable" Probability Measure?

- This "uniform" principle also implies that, for any set $`A` of the form $`[a,b], (a,b), [a,b)`, or $`(a, b]`, we have $`P(A)=b-a`.

## What is a "Reasonable" Probability Measure?

- Third, if we ask what is the probability that the value of $`X` falls into one or more disjoint intervals, naturally the answer should be the sum of probabilities of each intervals. This leads to the requirement known as "finite additivity":

$$`P(A\cup B)=P(A)+P(B) \text{ when } A \cap B = \emptyset`

# What is a "Reasonable" Probability Measure?: Continued
%%%
vertical := true
%%%

- Fourth, we would like to extend "finite additivity" to "countable additivity" to account for the problems like:

$$`1=P([0,1])=P(\{0\}\cup [1,\tfrac{1}{2}]\cup (\tfrac{1}{2}, \tfrac{1}{4}]\cup (\tfrac{1}{4},\tfrac{1}{8}] \cup \cdots )`

## What is a "Reasonable" Probability Measure?: Continued

- Fifth, however, we could not expect "uncountable additivity." If this was true: we would encounter blatant paradoxes: $`1=P([0,1])=P(\cup_{x \in [0,1]} \{x\}) =\sum_{x\in [0,1]} P(\{x\})=0`.

## What is a "Reasonable" Probability Measure?: Continued

- Sixth, the "uniform" would also suggest that if we "shift" any subset of $`[0,1]` by a fixed amount, the probability of the shifted subset should equal the probability of the original subset. That is, for $`A\subseteq [0,1]` and $`0 \le r < 1`, if we define its $`r`-shift as $`A\oplus r=\{a+r: a\in A, a+r\leq 1\} \cup\{a+r-1: a\in A, a+r> 1\}`. Then $`P(A\oplus r)=P(A)`.

## What is a "Reasonable" Probability Measure?: Continued

- However, it turns out that there is a contradiction if we assume *all* sets get a probability.

# A Proof By Contradiction
%%%
vertical := true
%%%

:::frame
*Proposition 1.2.6.* Let $`A \subseteq [0,1]`. It is impossible to define $`P(A)` that satisfies:

1. for interval $`A` in the forms of $`[a,b], (a,b), [a,b),(a, b]`, $`P(A)=b-a`;
2. countable additivity: $`P(\cup_{n=1}^{\infty} A_n)=\sum_{n=1}^{\infty} P(A_n)` if all $`A_n` are disjoint;
3. $`P(A\oplus r)=P(A)`.
:::

## A Proof By Contradiction

- *Proof.* Assume to the contrary that it is possible to define such a probability measure. Here we define an equivalence relation on $`[0,1]`: $`x\sim y` if and only if $`x-y` is a rational number. This equivalence relation would induce a partition on $`[0,1]`.

## A Proof By Contradiction

- By the Axiom of Choice, define $`H \subseteq [0,1]` by picking exactly one element from each disjoint subset in the partition. We assume $`0\not\in H` as we can always replace it with $`0.5` ($`0\sim 0.5`).

# A Limitation of Probability Measure: continued
%%%
vertical := true
%%%

- *Proof, continued.* Let $`r_1, r_2 \in [0,1) \cap \mathbf{Q}`. For $`r_1\neq r_2`, $`H\oplus r_1` and $`H\oplus r_2` are disjoint.

## A Limitation of Probability Measure: continued

- If not, we can find $`x\in [0,1]` such that $`x\in H\oplus r_1` and $`x\in H\oplus r_2`. Then there are $`h_1\neq h_2 \in H` such that $`x=h_1\oplus r_1=h_2\oplus r_2`. As a result, $`x\sim h_1` and $`x\sim h_2`, and we must accept that $`h_1\sim h_2`. However, this contradicts the definition of $`H`.

## A Limitation of Probability Measure: continued

- It is also easy to check that $`[0,1]=\cup_{r \in \mathbf{Q} \cap [0,1)} (H\oplus r)` since each element in $`[0,1]` must be equivalent to an element in $`H`.

## A Limitation of Probability Measure: continued

- Finally, by *countable* additivity: $`1=P((0,1])=P(\cup_{r \in \mathbf{Q} \cap [0,1]} (H\oplus r) )=\sum_{r \in \mathbf{Q} \cap [0,1)} P(H\oplus r)`. That is: $`1=\sum_{r \in \mathbf{Q} \cap [0,1)} P(H)`.
- However, this is impossible! The sum must either be $`0` or $`\infty`, but never 1.

# Formalized in Lean
%%%
vertical := true
%%%

The argument above, checked by the Lean kernel: no `sorry`, every step verified.

## The mod-1 shift

```lean -panel
open scoped Classical

/-- The "r-shift" $A \oplus r$ from the slides: translate every point of `A` by `r`,
wrapping back into `[0,1)` modulo `1`. -/
noncomputable def shift (A : Set ℝ) (r : ℝ) : Set ℝ :=
  (fun a => if a + r < 1 then a + r else a + r - 1) '' A
```

## An equivalence relation on $`[0,1)`

```lean -panel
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
```

## The Vitali set `H`

```lean -panel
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
```

## `H` has exactly one point per class

```lean -panel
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

/-- Every point `x` of `[0,1)` is `ratEquiv` to the representative of its class. -/
theorem ratEquiv_out (x : ℝ) (hx : x ∈ Set.Ico (0:ℝ) 1) :
    ratEquiv ((Quotient.out (Quotient.mk mySetoid (⟨x, hx⟩ : Set.Ico (0:ℝ) 1))
      : Set.Ico (0:ℝ) 1) : ℝ) x := by
  have h2 : Quotient.mk mySetoid
      (Quotient.out (Quotient.mk mySetoid (⟨x, hx⟩ : Set.Ico (0:ℝ) 1)))
      = Quotient.mk mySetoid (⟨x, hx⟩ : Set.Ico (0:ℝ) 1) :=
    Quotient.out_eq _
  exact Quotient.exact h2
```

## The countably many shift amounts

```lean -panel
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
```

## The shifts of `H` are pairwise disjoint

```lean -stretch -panel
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
```

## The shifts of `H` cover $`[0,1)`

```lean -stretch -panel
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
    · have hreal : ((-q0 : ℚ) : ℝ) = x - h := by push_cast; linarith
      have hqr0 : (0:ℝ) ≤ ((-q0 : ℚ) : ℝ) := by rw [hreal]; linarith
      have hqr1 : ((-q0 : ℚ) : ℝ) < 1 := by rw [hreal]; linarith
      have hq_0 : (0:ℚ) ≤ -q0 := by exact_mod_cast hqr0
      have hq_1 : (-q0 : ℚ) < 1 := by exact_mod_cast hqr1
      refine ⟨⟨-q0, hq_0, hq_1⟩, h, hmemH, ?_⟩
      show (if h + ((-q0 : ℚ) : ℝ) < 1 then h + ((-q0 : ℚ) : ℝ) else h + ((-q0 : ℚ) : ℝ) - 1) = x
      rw [if_pos (by rw [hreal]; linarith), hreal]
      ring
    · rw [not_le] at hnn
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
```

## Putting it together: Proposition 1.2.6

```lean -stretch -panel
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
```
