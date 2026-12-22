import Chapter5Proofs.Inequalities
import Chapter5Proofs.AlmostSureConvergence
import Chapter5Proofs.ConvergenceInProbability
import Mathlib.Probability.StrongLaw

open MeasureTheory Set Filter ProbabilityTheory
open scoped ENNReal Topology Classical ProbabilityTheory

variable {Ω : Type*} [MeasurableSpace Ω]

/-! ## A finite-sum helper for `Exp`

Neither `Chapter4Proofs.lean` nor `Chapter5Proofs/Inequalities.lean` has an `n`-ary/`Finset`-sum
version of `exp_add` (only the two-term case, `exp_add` itself) — the Laws of Large Numbers below
need to move `Exp` across a `Finset.sum` repeatedly (e.g. `Exp(∑ᵢ Xᵢ) = ∑ᵢ Exp(Xᵢ)`), so we build
that helper here first, by induction on the `Finset`, reusing `exp_add`/`HasFiniteExp.add` at each
step (the same proof shape `nnExp_partialSum` in `Chapter4Proofs.lean` uses for `NNExp`). -/
theorem exp_finset_sum {ι : Type*} [DecidableEq ι] {f : ι → Ω → ℝ} (s : Finset ι)
    (hfm : ∀ i ∈ s, Measurable (f i)) (P : Measure Ω) [IsProbabilityMeasure P]
    (hffin : ∀ i ∈ s, HasFiniteExp (f i) P) :
    HasFiniteExp (fun ω => ∑ i ∈ s, f i ω) P ∧
      Exp (fun ω => ∑ i ∈ s, f i ω) P = ∑ i ∈ s, Exp (f i) P := by
  classical
  induction s using Finset.induction with
  | empty =>
    refine ⟨?_, ?_⟩
    · simpa using hasFiniteExp_const 0 P
    · simp [exp_const 0 P]
  | insert j t hjt ih =>
    have hfmj : Measurable (f j) := hfm j (Finset.mem_insert_self j t)
    have hffinj : HasFiniteExp (f j) P := hffin j (Finset.mem_insert_self j t)
    have hfmt : ∀ i ∈ t, Measurable (f i) := fun i hi => hfm i (Finset.mem_insert_of_mem hi)
    have hffint : ∀ i ∈ t, HasFiniteExp (f i) P := fun i hi => hffin i (Finset.mem_insert_of_mem hi)
    obtain ⟨hfint, hexpt⟩ := ih hfmt hffint
    have hsum_m : Measurable (fun ω => ∑ i ∈ t, f i ω) := Finset.measurable_sum _ hfmt
    have heq : (fun ω => ∑ i ∈ insert j t, f i ω) = (fun ω => f j ω + ∑ i ∈ t, f i ω) := by
      funext ω; rw [Finset.sum_insert hjt]
    refine ⟨?_, ?_⟩
    · rw [heq]; exact HasFiniteExp.add hfmj hsum_m P hffinj hfint
    · rw [heq, exp_add hfmj hsum_m P hffinj hfint, hexpt, Finset.sum_insert hjt]

/-! ## Weak Law of Large Numbers Version 1

**Formalization note:** the book hypothesizes that `X₁, X₂, …` are *independent* with common
mean `μ` and variance uniformly bounded by `σ²`. Its own proof (Chebyshev applied to `Sₙ/n`)
only ever consumes pairwise **uncorrelatedness** — `E[(Xᵢ-μ)(Xⱼ-μ)]=0` for `i≠j` — not the full
strength of independence. Deriving that uncorrelatedness *from* independence, for general
(non-simple) random variables, needs exactly the "independence ⟹ `E[fg]=E[f]E[g]`" fact that
`Chapter4Proofs.lean` flagged as hitting a reproducible Lean elaborator performance wall (see its
note above `nnExp_linear`/below `IndepPair.comp`) — only the *simple*-RV case is proved there.
Rather than re-attempt that wall here, we hypothesize the pairwise-uncorrelated condition
directly, which is both classically well-known to be sufficient on its own (the "L² weak law") and
literally what the proof below uses. -/
theorem wlln_v1 {X : ℕ → Ω → ℝ} (hXm : ∀ n, Measurable (X n)) (P : Measure Ω)
    [IsProbabilityMeasure P] {μ : ℝ} (hmean : ∀ n, Exp (X n) P = μ)
    (hXfin : ∀ n, HasFiniteExp (X n) P)
    (hcfin : ∀ i j, HasFiniteExp (fun ω => (X i ω - μ) * (X j ω - μ)) P)
    {σ2 : ℝ} (hvar : ∀ n, Variance (X n) P ≤ σ2)
    (huncorr : ∀ i j, i ≠ j → Exp (fun ω => (X i ω - μ) * (X j ω - μ)) P = 0) :
    ConvergesInProb (fun n ω => (∑ i ∈ Finset.range n, X i ω) / n) (fun _ => μ) P := by
  classical
  -- `σ2 ≥ 0`, since it bounds a `Variance`, which is an `Exp` of a nonnegative function.
  have hσ2nn : 0 ≤ σ2 := le_trans (exp_nonneg_of_nonneg (fun ω => sq_nonneg _) P) (hvar 0)
  -- `Sₙ := ∑ᵢ Xᵢ` has finite expectation `nμ`.
  have hSfin : ∀ n, HasFiniteExp (fun ω => ∑ i ∈ Finset.range n, X i ω) P ∧
      Exp (fun ω => ∑ i ∈ Finset.range n, X i ω) P = n * μ := by
    intro n
    obtain ⟨hfin, hexp⟩ := exp_finset_sum (Finset.range n) (fun i _ => hXm i) P (fun i _ => hXfin i)
    refine ⟨hfin, ?_⟩
    rw [hexp, Finset.sum_congr rfl (fun i _ => hmean i), Finset.sum_const, Finset.card_range,
      nsmul_eq_mul]
  have hSm : ∀ n, Measurable (fun ω => ∑ i ∈ Finset.range n, X i ω) :=
    fun n => Finset.measurable_sum _ (fun i _ => hXm i)
  -- The double sum `∑ᵢ∑ⱼ (Xᵢ-μ)(Xⱼ-μ)` has finite expectation `≤ n·σ2`.
  have hYYm : ∀ i j, Measurable (fun ω => (X i ω - μ) * (X j ω - μ)) :=
    fun i j => ((hXm i).sub_const μ).mul ((hXm j).sub_const μ)
  have hinner_m : ∀ i n, Measurable (fun ω => ∑ j ∈ Finset.range n, (X i ω - μ) * (X j ω - μ)) :=
    fun i n => Finset.measurable_sum _ (fun j _ => hYYm i j)
  have hinner : ∀ i n, HasFiniteExp (fun ω => ∑ j ∈ Finset.range n, (X i ω - μ) * (X j ω - μ)) P ∧
      Exp (fun ω => ∑ j ∈ Finset.range n, (X i ω - μ) * (X j ω - μ)) P
        = ∑ j ∈ Finset.range n, Exp (fun ω => (X i ω - μ) * (X j ω - μ)) P :=
    fun i n => exp_finset_sum (Finset.range n) (fun j _ => hYYm i j) P (fun j _ => hcfin i j)
  have hdiag : ∀ i, Exp (fun ω => (X i ω - μ) * (X i ω - μ)) P = Variance (X i) P := by
    intro i
    unfold Variance
    rw [hmean i]
    congr 1
    funext ω
    ring
  have hsum_i : ∀ i n, i ∈ Finset.range n →
      ∑ j ∈ Finset.range n, Exp (fun ω => (X i ω - μ) * (X j ω - μ)) P ≤ σ2 := by
    intro i n hi
    rw [← Finset.sum_erase_add _ _ hi]
    have hzero : ∑ j ∈ (Finset.range n).erase i,
        Exp (fun ω => (X i ω - μ) * (X j ω - μ)) P = 0 := by
      apply Finset.sum_eq_zero
      intro j hj
      exact huncorr i j (fun h => (Finset.mem_erase.mp hj).1 h.symm)
    rw [hzero, zero_add, hdiag i]
    exact hvar i
  have houter : ∀ n,
      HasFiniteExp (fun ω => ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n,
        (X i ω - μ) * (X j ω - μ)) P ∧
      Exp (fun ω => ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n,
        (X i ω - μ) * (X j ω - μ)) P ≤ n * σ2 := by
    intro n
    obtain ⟨hfin, hexp⟩ := exp_finset_sum (Finset.range n) (fun i _ => hinner_m i n) P
      (fun i _ => (hinner i n).1)
    refine ⟨hfin, ?_⟩
    rw [hexp]
    calc ∑ i ∈ Finset.range n, Exp (fun ω => ∑ j ∈ Finset.range n, (X i ω - μ) * (X j ω - μ)) P
        = ∑ i ∈ Finset.range n,
            ∑ j ∈ Finset.range n, Exp (fun ω => (X i ω - μ) * (X j ω - μ)) P :=
          Finset.sum_congr rfl (fun i _ => (hinner i n).2)
      _ ≤ ∑ i ∈ Finset.range n, σ2 := Finset.sum_le_sum (fun i hi => hsum_i i n hi)
      _ = n * σ2 := by rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  -- Pointwise algebra: `(Sₙ(ω)-nμ)² = ∑ᵢ∑ⱼ(Xᵢ(ω)-μ)(Xⱼ(ω)-μ)`.
  have hptwise : ∀ n ω, ((∑ i ∈ Finset.range n, X i ω) - n * μ) ^ 2
      = ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n, (X i ω - μ) * (X j ω - μ) := by
    intro n ω
    have h1 : (∑ i ∈ Finset.range n, X i ω) - n * μ = ∑ i ∈ Finset.range n, (X i ω - μ) := by
      rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    rw [h1, sq, Finset.sum_mul_sum]
  -- Variance of `Sₙ/n` is `≤ σ2/n`, and `E(Sₙ/n) = μ`, for `n ≥ 1`.
  have hkey : ∀ n, 1 ≤ n →
      Exp (fun ω => (∑ i ∈ Finset.range n, X i ω) / n) P = μ ∧
      HasFiniteExp (fun ω => ((∑ i ∈ Finset.range n, X i ω) / n -
        Exp (fun ω => (∑ i ∈ Finset.range n, X i ω) / n) P) ^ 2) P ∧
      Variance (fun ω => (∑ i ∈ Finset.range n, X i ω) / n) P ≤ σ2 / n := by
    intro n hn
    have hnR : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (by omega)
    have heqdiv : (fun ω => (∑ i ∈ Finset.range n, X i ω) / n)
        = (fun ω => (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, X i ω) := by
      funext ω; rw [div_eq_inv_mul]
    have hSnfin := (hSfin n).1
    have hSnexp := (hSfin n).2
    have hexpdiv : Exp (fun ω => (∑ i ∈ Finset.range n, X i ω) / n) P = μ := by
      rw [heqdiv, exp_const_mul (hSm n) P hSnfin, hSnexp]
      field_simp
    refine ⟨hexpdiv, ?_, ?_⟩
    · have houterfin := (houter n).1
      have heqsq : (fun ω => ((∑ i ∈ Finset.range n, X i ω) / n -
            Exp (fun ω => (∑ i ∈ Finset.range n, X i ω) / n) P) ^ 2)
          = (fun ω => ((n : ℝ) ^ 2)⁻¹ * ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n,
              (X i ω - μ) * (X j ω - μ)) := by
        funext ω
        rw [hexpdiv, ← hptwise n ω]
        field_simp
      rw [heqsq]
      exact HasFiniteExp.const_mul (Finset.measurable_sum _ (fun i _ => hinner_m i n)) P
        houterfin _
    · unfold Variance
      rw [hexpdiv]
      have heqsq : (fun ω => ((∑ i ∈ Finset.range n, X i ω) / n - μ) ^ 2)
          = (fun ω => ((n : ℝ) ^ 2)⁻¹ * ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n,
              (X i ω - μ) * (X j ω - μ)) := by
        funext ω
        rw [← hptwise n ω]
        field_simp
      rw [heqsq, exp_const_mul (Finset.measurable_sum _ (fun i _ => hinner_m i n)) P
        (houter n).1]
      have h1 : Exp (fun ω => ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n,
          (X i ω - μ) * (X j ω - μ)) P ≤ n * σ2 := (houter n).2
      have hnn : (0:ℝ) ≤ ((n:ℝ)^2)⁻¹ := by positivity
      calc ((n:ℝ) ^ 2)⁻¹ * Exp (fun ω => ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n,
            (X i ω - μ) * (X j ω - μ)) P
          ≤ ((n:ℝ) ^ 2)⁻¹ * ((n:ℝ) * σ2) := mul_le_mul_of_nonneg_left h1 hnn
        _ = σ2 / n := by field_simp
  intro ε hε
  have hbound : ∀ n, 1 ≤ n →
      (P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / n - μ|}).toReal ≤ σ2 / (n * ε ^ 2) := by
    intro n hn
    obtain ⟨hexpdiv, hYfin, hVarbound⟩ := hkey n hn
    have hcheb := chebyshev_inequality
      ((Finset.measurable_sum (Finset.range n) (fun i _ => hXm i)).div_const (n : ℝ))
      P hYfin hε (α := ε)
    rw [hexpdiv] at hcheb
    calc (P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / n - μ|}).toReal
        ≤ Variance (fun ω => (∑ i ∈ Finset.range n, X i ω) / n) P / ε ^ 2 := hcheb
      _ ≤ (σ2 / n) / ε ^ 2 := by gcongr
      _ = σ2 / (n * ε ^ 2) := by ring
  have htoRealNonneg : ∀ n : ℕ, 0 ≤ (P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / n - μ|}).toReal :=
    fun _ => ENNReal.toReal_nonneg
  have hRHStendsto : Tendsto (fun n : ℕ => σ2 / (n * ε ^ 2)) atTop (𝓝 0) := by
    have h1 : Tendsto (fun n : ℕ => (n : ℝ) * ε ^ 2) atTop atTop :=
      Tendsto.atTop_mul_const (by positivity) tendsto_natCast_atTop_atTop
    simpa using h1.const_div_atTop σ2
  have htoRealTendsto :
      Tendsto (fun n => (P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / n - μ|}).toReal)
        atTop (𝓝 0) :=
    squeeze_zero' (Eventually.of_forall htoRealNonneg)
      (by filter_upwards [eventually_ge_atTop 1] with n hn using hbound n hn) hRHStendsto
  have heq3 : (fun n => P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / n - μ|})
      = fun n => ENNReal.ofReal
          ((P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / n - μ|}).toReal) :=
    funext fun n => (ENNReal.ofReal_toReal (measure_ne_top P _)).symm
  rw [heq3]
  exact (ENNReal.continuous_ofReal.tendsto (0:ℝ)).comp htoRealTendsto

/-! ## Strong Law of Large Numbers Version 2

**Formalization note (Mathlib bridge, not from-scratch):** every other result in this chapter is
proved from scratch against this course's own `Exp`/`HasFiniteExp`/`IndepRVs` vocabulary, matching
chapters 1-4's norm of never citing a packaged Mathlib theorem for the chapter's actual content.
This theorem is the one deliberate exception. The book's own proof (truncation `Yᵢ=Xᵢ𝟙_{Xᵢ≤i}`,
then a dyadic subsequence `aₖ=⌊αᵏ⌋` sandwich argument, slides "Proof OF SLLN V2: Parts I-VII") is
*exactly* Etemadi's proof, which Mathlib already has as `ProbabilityTheory.strong_law_ae_real` in
`Mathlib.Probability.StrongLaw` — but as ~870 lines built entirely on Mathlib's own
`Integrable`/`IndepFun`/`IdentDistrib`/`∫` machinery, not on this chapter's `Exp`/`IsSimpleRV`
framework. Re-deriving Etemadi's argument a second time through this chapter's from-scratch
primitives would mean first building a general "`Exp` agrees with Mathlib's `∫`" compatibility
layer that doesn't exist anywhere in chapters 1-4 (they never needed it, having avoided Mathlib's
integral entirely) — a substantial side-project with no payoff beyond this one citation, and
not something the few hours available for this chapter can responsibly absorb. So this theorem is
stated in Mathlib's own native vocabulary (`Integrable`, the pairwise-independence notation
`⟂ᵢ[P]`, `IdentDistrib`, and `∫ ω, X 0 ω ∂P` for the limiting mean) rather than this chapter's
`HasFiniteExp`/`IndepRVs`/`Exp` — but the *conclusion* still uses this chapter's own `ConvergesAS`
from `AlmostSureConvergence.lean`, so it plugs back into the rest of the chapter's vocabulary. -/
theorem slln_v2 (X : ℕ → Ω → ℝ) (hXm : ∀ n, Measurable (X n)) (P : Measure Ω)
    [IsProbabilityMeasure P] (hint : Integrable (X 0) P)
    (hindep : Pairwise (fun i j => X i ⟂ᵢ[P] X j)) (hident : ∀ i, IdentDistrib (X i) (X 0) P P) :
    ConvergesAS (fun n ω => (∑ i ∈ Finset.range n, X i ω) / n) (fun _ => ∫ ω, X 0 ω ∂P) P := by
  have hae := ProbabilityTheory.strong_law_ae_real X hint hindep hident
  show P {ω | Tendsto (fun n => (∑ i ∈ Finset.range n, X i ω) / n) atTop
      (𝓝 (∫ ω, X 0 ω ∂P))} = 1
  set L : Ω → ℝ := fun _ => ∫ ω, X 0 ω ∂P with hLdef
  set Z : ℕ → Ω → ℝ := fun n ω => (∑ i ∈ Finset.range n, X i ω) / n with hZdef
  have hZm : ∀ n, Measurable (Z n) :=
    fun n => (Finset.measurable_sum _ (fun i _ => hXm i)).div_const (n : ℝ)
  have hLm : Measurable L := measurable_const
  have hmeasSet : MeasurableSet {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} := by
    rw [convergesSet_eq Z L]
    refine MeasurableSet.iInter fun k => ?_
    rw [liminf_eq_iUnion_iInter]
    exact MeasurableSet.iUnion fun n => MeasurableSet.iInter fun i =>
      MeasurableSet.iInter fun _ => measurableSet_lt ((hZm i).sub hLm).abs measurable_const
  have hcompl : P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))}ᶜ = 0 :=
    MeasureTheory.ae_iff.mp hae
  have heq : P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))}ᶜ
      = 1 - P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} := prob_compl_eq_one_sub hmeasSet
  rw [hcompl] at heq
  have hle1 : (1 : ℝ≥0∞) ≤ P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} :=
    tsub_eq_zero_iff_le.mp heq.symm
  exact le_antisymm prob_le_one hle1

/-! ## Weak Law of Large Numbers Version 2

**Formalization note:** the book's own remark — WLLN v2 follows from SLLN v2 because almost sure
convergence implies convergence in probability — is literally `as_implies_inProb` applied to
`slln_v2`'s conclusion. -/
theorem wlln_v2 (X : ℕ → Ω → ℝ) (hXm : ∀ n, Measurable (X n)) (P : Measure Ω)
    [IsProbabilityMeasure P] (hint : Integrable (X 0) P)
    (hindep : Pairwise (fun i j => X i ⟂ᵢ[P] X j)) (hident : ∀ i, IdentDistrib (X i) (X 0) P P) :
    ConvergesInProb (fun n ω => (∑ i ∈ Finset.range n, X i ω) / n) (fun _ => ∫ ω, X 0 ω ∂P) P :=
  as_implies_inProb (fun n => (Finset.measurable_sum _ (fun i _ => hXm i)).div_const (n : ℝ))
    measurable_const P (slln_v2 X hXm P hint hindep hident)

/-! ## Strong Law of Large Numbers Version 1 (4th moment)

A small reusable AM-GM building block for the `Xᵢ²Xⱼ²` ("2+2") pattern in the `Sₙ⁴` expansion
below: `U²V² ≤ (U⁴+V⁴)/2` pointwise (from `(U²-V²)² ≥ 0`), so a uniform 4th-moment bound lifts to
a uniform bound on `E[U²V²]` — note this needs *no* independence/uncorrelatedness hypothesis at
all (unlike the book's own route, which bounds `E[Xᵢ²]≤a+1` then invokes independence to get
`E[Xᵢ²Xⱼ²]≤(a+1)²`); it also avoids `cauchy_schwarz_inequality`'s strict-positivity hypotheses,
which would fail on a degenerate (a.e. zero) `Xᵢ`. -/
theorem exp_sq_mul_sq_le {U V : Ω → ℝ} (hUm : Measurable U) (hVm : Measurable V) (P : Measure Ω)
    [IsProbabilityMeasure P] {c : ℝ} (hUfin : HasFiniteExp (fun ω => (U ω) ^ 4) P)
    (hVfin : HasFiniteExp (fun ω => (V ω) ^ 4) P)
    (hUle : Exp (fun ω => (U ω) ^ 4) P ≤ c) (hVle : Exp (fun ω => (V ω) ^ 4) P ≤ c) :
    HasFiniteExp (fun ω => (U ω) ^ 2 * (V ω) ^ 2) P ∧
      Exp (fun ω => (U ω) ^ 2 * (V ω) ^ 2) P ≤ c := by
  have hAMGM : ∀ ω, (U ω) ^ 2 * (V ω) ^ 2 ≤ ((U ω) ^ 4 + (V ω) ^ 4) / 2 := by
    intro ω; nlinarith [sq_nonneg ((U ω) ^ 2 - (V ω) ^ 2)]
  have hUm4 : Measurable (fun ω => (U ω) ^ 4) := hUm.pow_const 4
  have hVm4 : Measurable (fun ω => (V ω) ^ 4) := hVm.pow_const 4
  have hUVm4 : Measurable (fun ω => (U ω) ^ 4 + (V ω) ^ 4) := hUm4.add hVm4
  have hSm : Measurable (fun ω => ((U ω) ^ 4 + (V ω) ^ 4) / 2) := hUVm4.div_const 2
  have hUVfin4 : HasFiniteExp (fun ω => (U ω) ^ 4 + (V ω) ^ 4) P :=
    HasFiniteExp.add hUm4 hVm4 P hUfin hVfin
  have heqhalf : (fun ω => ((U ω) ^ 4 + (V ω) ^ 4) / 2)
      = (fun ω => (1 / 2 : ℝ) * ((U ω) ^ 4 + (V ω) ^ 4)) := by funext ω; ring
  have hSfin : HasFiniteExp (fun ω => ((U ω) ^ 4 + (V ω) ^ 4) / 2) P := by
    rw [heqhalf]; exact HasFiniteExp.const_mul hUVm4 P hUVfin4 (1 / 2)
  have hUVnn_fin : HasFiniteExp (fun ω => (U ω) ^ 2 * (V ω) ^ 2) P :=
    hasFiniteExp_of_nonneg_le (fun ω => by positivity) (fun ω => by positivity) hAMGM P hSfin
  refine ⟨hUVnn_fin, ?_⟩
  have hUVm2 : Measurable (fun ω => (U ω) ^ 2 * (V ω) ^ 2) := (hUm.pow_const 2).mul (hVm.pow_const 2)
  have hmono := exp_mono hUVm2 hSm P hUVnn_fin hSfin hAMGM
  have hSexp : Exp (fun ω => ((U ω) ^ 4 + (V ω) ^ 4) / 2) P ≤ c := by
    rw [heqhalf, exp_const_mul hUVm4 P hUVfin4, exp_add hUm4 hVm4 P hUfin hVfin]
    linarith [hUle, hVle]
  linarith [hmono, hSexp]

/-- A function dominated in absolute value by a nonnegative, finite-expectation function itself
has finite expectation (`X⁺,X⁻ ≤ |X| ≤ G` pointwise, then `nnExp_mono`). Needed below since the
4-fold products `Xₚ·Xq·Xᵣ·Xₛ` in the `Sₙ⁴` expansion aren't themselves nonnegative. -/
theorem hasFiniteExp_of_abs_le {X G : Ω → ℝ} (hGnn : ∀ ω, 0 ≤ G ω) (hle : ∀ ω, |X ω| ≤ G ω)
    (P : Measure Ω) [IsProbabilityMeasure P] (hGfin : HasFiniteExp G P) :
    HasFiniteExp X P := by
  have hGeq : G⁺ = G := funext fun ω => by rw [posPart_apply]; exact max_eq_left (hGnn ω)
  have hGP : NNExp G hGnn P ≠ ∞ := by
    rw [← nnExp_congr (fun ω => posPart_nonneg (G ω)) hGnn hGeq P]; exact hGfin.1
  have hXp : ∀ ω, X⁺ ω ≤ G ω := fun ω => by
    rw [posPart_apply]; exact max_le ((le_abs_self _).trans (hle ω)) (hGnn ω)
  have hXn : ∀ ω, X⁻ ω ≤ G ω := fun ω => by
    rw [negPart_apply]; exact max_le ((neg_le_abs _).trans (hle ω)) (hGnn ω)
  exact ⟨ne_top_of_le_ne_top hGP (nnExp_mono (fun ω => posPart_nonneg (X ω)) hGnn hXp P),
    ne_top_of_le_ne_top hGP (nnExp_mono (fun ω => negPart_nonneg (X ω)) hGnn hXn P)⟩

/-- **Strong Law of Large Numbers Version 1** (slide): for independent `X₁,X₂,…` with mean `0`
(the book's own WLOG reduction from a general common mean `μ`, folded directly into the
hypotheses here rather than re-derived as a translation step) and 4th moment uniformly bounded by
`a`, `Sₙ/n → 0` almost surely.

**Formalization note:** the book expands `E(Sₙ⁴)` into four multinomial-pattern term types
(`Xᵢ⁴`, `XᵢXⱼ³`, `XᵢXⱼXₖ²`, `Xᵢ²Xⱼ²`) via independence + mean zero. There is actually a *fifth*
pattern the book's own list omits — four pairwise-distinct indices, `XᵢXⱼXₖXₗ` — which also
vanishes by the same independence+mean-zero reasoning (`E[XᵢXⱼXₖXₗ]=E[Xᵢ]E[Xⱼ]E[Xₖ]E[Xₗ]=0`); we
hypothesize it too (`hcross1111`). As in `wlln_v1`, deriving any of these vanishing facts *from*
independence for general (non-simple) RVs needs the "independence ⟹ `E[fg]=E[f]E[g]`" fact
`Chapter4Proofs.lean` flagged as an unformalized wall, so we hypothesize them directly — this is
what the book's own proof actually consumes, term-by-term. The `Xᵢ²Xⱼ²` ("2+2") pattern needs *no*
such hypothesis at all: `exp_sq_mul_sq_le` above bounds it via AM-GM alone. -/
theorem slln_v1 {X : ℕ → Ω → ℝ} (hXm : ∀ n, Measurable (X n)) (P : Measure Ω)
    [IsProbabilityMeasure P] (hmean0 : ∀ n, Exp (X n) P = 0)
    {a : ℝ} (hfourth : ∀ n, HasFiniteExp (fun ω => (X n ω) ^ 4) P)
    (ha : ∀ n, Exp (fun ω => (X n ω) ^ 4) P ≤ a)
    (hcross3fin : ∀ p q, HasFiniteExp (fun ω => X p ω * (X q ω) ^ 3) P)
    (hcross3 : ∀ p q, p ≠ q → Exp (fun ω => X p ω * (X q ω) ^ 3) P = 0)
    (hcross4fin : ∀ p q r, HasFiniteExp (fun ω => X p ω * X q ω * (X r ω) ^ 2) P)
    (hcross4 : ∀ p q r, p ≠ q → q ≠ r → p ≠ r →
      Exp (fun ω => X p ω * X q ω * (X r ω) ^ 2) P = 0)
    (hcross1111fin : ∀ p q r s, HasFiniteExp (fun ω => X p ω * X q ω * X r ω * X s ω) P)
    (hcross1111 : ∀ p q r s, p ≠ q → p ≠ r → p ≠ s → q ≠ r → q ≠ s → r ≠ s →
      Exp (fun ω => X p ω * X q ω * X r ω * X s ω) P = 0) :
    ConvergesAS (fun n ω => (∑ i ∈ Finset.range n, X i ω) / n) (fun _ => 0) P := by
  have ha0 : 0 ≤ a := le_trans (exp_nonneg_of_nonneg (fun ω => by positivity) P) (ha 0)
  have hXm2 : ∀ p, Measurable (fun ω => (X p ω) ^ 2) := fun p => (hXm p).pow_const 2
  have hXm3 : ∀ p, Measurable (fun ω => (X p ω) ^ 3) := fun p => (hXm p).pow_const 3
  -- `E[Xᵢ²Xⱼ²] ≤ a` for every `i,j` (needs no hypothesis beyond `hfourth`/`ha`).
  have hsqsq : ∀ i j, HasFiniteExp (fun ω => (X i ω) ^ 2 * (X j ω) ^ 2) P ∧
      Exp (fun ω => (X i ω) ^ 2 * (X j ω) ^ 2) P ≤ a :=
    fun i j => exp_sq_mul_sq_le (hXm i) (hXm j) P (hfourth i) (hfourth j) (ha i) (ha j)
  -- `E[Xᵢ²·Xₖ·Xₗ] = 0` whenever `k ≠ l` (regardless of how `i` relates to `k,l`): either `i ∈
  -- {k,l}` (the `XᵢXⱼ³` pattern, `hcross3`) or `i,k,l` are pairwise distinct (the `XᵢXⱼXₖ²`
  -- pattern, `hcross4`).
  have hvanish_sq_mul : ∀ i k l : ℕ, k ≠ l →
      Exp (fun ω => (X i ω) ^ 2 * X k ω * X l ω) P = 0 := by
    intro i k l hkl
    rcases eq_or_ne k i with hki | hki
    · subst hki
      have heq : (fun ω => (X k ω) ^ 2 * X k ω * X l ω) = (fun ω => X l ω * (X k ω) ^ 3) := by
        funext ω; ring
      rw [heq]
      exact hcross3 l k hkl.symm
    · rcases eq_or_ne l i with hli | hli
      · subst hli
        have heq : (fun ω => (X l ω) ^ 2 * X k ω * X l ω) = (fun ω => X k ω * (X l ω) ^ 3) := by
          funext ω; ring
        rw [heq]
        exact hcross3 k l hkl
      · have heq : (fun ω => (X i ω) ^ 2 * X k ω * X l ω)
            = (fun ω => X k ω * X l ω * (X i ω) ^ 2) := by funext ω; ring
        rw [heq]
        exact hcross4 k l i hkl hli hki
  -- Every 4-fold product `Xₚ·Xq·Xᵣ·Xₛ` has finite expectation, via the 4-term AM-GM bound
  -- `|abcd| ≤ (a⁴+b⁴+c⁴+d⁴)/4` — this needs no case analysis on how `p,q,r,s` coincide.
  have habs4 : ∀ (ω : Ω) (p q r s : ℕ), |X p ω * X q ω * X r ω * X s ω|
      ≤ ((X p ω) ^ 4 + (X q ω) ^ 4 + (X r ω) ^ 4 + (X s ω) ^ 4) / 4 := by
    intro ω p q r s
    rw [abs_le]
    constructor <;>
      nlinarith [sq_nonneg ((X p ω) ^ 2 - (X q ω) ^ 2), sq_nonneg ((X r ω) ^ 2 - (X s ω) ^ 2),
        sq_nonneg (X p ω * X q ω - X r ω * X s ω), sq_nonneg (X p ω * X q ω + X r ω * X s ω)]
  have hterm_fin : ∀ p q r s : ℕ, HasFiniteExp (fun ω => X p ω * X q ω * X r ω * X s ω) P := by
    intro p q r s
    have hm4 : ∀ t : ℕ, Measurable (fun ω => (X t ω) ^ 4) := fun t => (hXm t).pow_const 4
    have hmpq : Measurable (fun ω => (X p ω) ^ 4 + (X q ω) ^ 4) := (hm4 p).add (hm4 q)
    have hmrs : Measurable (fun ω => (X r ω) ^ 4 + (X s ω) ^ 4) := (hm4 r).add (hm4 s)
    have hmsum : Measurable (fun ω =>
        ((X p ω) ^ 4 + (X q ω) ^ 4) + ((X r ω) ^ 4 + (X s ω) ^ 4)) := hmpq.add hmrs
    have hGm : Measurable (fun ω =>
        (((X p ω) ^ 4 + (X q ω) ^ 4) + ((X r ω) ^ 4 + (X s ω) ^ 4)) / 4) := hmsum.div_const 4
    have hGnn : ∀ ω, 0 ≤ (((X p ω) ^ 4 + (X q ω) ^ 4) + ((X r ω) ^ 4 + (X s ω) ^ 4)) / 4 := by
      intro ω; positivity
    have h1 : HasFiniteExp (fun ω => (X p ω) ^ 4 + (X q ω) ^ 4) P :=
      HasFiniteExp.add (hm4 p) (hm4 q) P (hfourth p) (hfourth q)
    have h2 : HasFiniteExp (fun ω => (X r ω) ^ 4 + (X s ω) ^ 4) P :=
      HasFiniteExp.add (hm4 r) (hm4 s) P (hfourth r) (hfourth s)
    have h3 : HasFiniteExp (fun ω =>
        ((X p ω) ^ 4 + (X q ω) ^ 4) + ((X r ω) ^ 4 + (X s ω) ^ 4)) P :=
      HasFiniteExp.add hmpq hmrs P h1 h2
    have hGfin : HasFiniteExp (fun ω =>
        (((X p ω) ^ 4 + (X q ω) ^ 4) + ((X r ω) ^ 4 + (X s ω) ^ 4)) / 4) P := by
      have heq : (fun ω => (((X p ω) ^ 4 + (X q ω) ^ 4) + ((X r ω) ^ 4 + (X s ω) ^ 4)) / 4)
          = (fun ω => (1 / 4 : ℝ) *
              (((X p ω) ^ 4 + (X q ω) ^ 4) + ((X r ω) ^ 4 + (X s ω) ^ 4))) := by
        funext ω; ring
      rw [heq]
      exact HasFiniteExp.const_mul hmsum P h3 (1 / 4)
    have habs4' : ∀ ω, |X p ω * X q ω * X r ω * X s ω| ≤
        (((X p ω) ^ 4 + (X q ω) ^ 4) + ((X r ω) ^ 4 + (X s ω) ^ 4)) / 4 := by
      intro ω; have := habs4 ω p q r s; linarith
    exact hasFiniteExp_of_abs_le hGnn habs4' P hGfin
  -- For `i ≠ j`, `E[Xᵢ·Xⱼ·Xₖ²] = 0` for *every* `k` (whether `k=i`, `k=j`, or `k` is a third
  -- distinct index).
  have hvanish_ij_diag : ∀ i j : ℕ, i ≠ j → ∀ k : ℕ,
      Exp (fun ω => X i ω * X j ω * (X k ω) ^ 2) P = 0 := by
    intro i j hij k
    rcases eq_or_ne k i with hki | hki
    · subst hki
      have heq : (fun ω => X k ω * X j ω * (X k ω) ^ 2) = (fun ω => X j ω * (X k ω) ^ 3) := by
        funext ω; ring
      rw [heq]; exact hcross3 j k hij.symm
    · rcases eq_or_ne k j with hkj | hkj
      · subst hkj
        have heq : (fun ω => X i ω * X k ω * (X k ω) ^ 2) = (fun ω => X i ω * (X k ω) ^ 3) := by
          funext ω; ring
        rw [heq]; exact hcross3 i k hij
      · exact hcross4 i j k hij hkj.symm hki.symm
  -- For `i ≠ j`, `k ≠ l`, and `{k,l} ≠ {i,j}` (as an ordered pair, excluding both `(k,l)=(i,j)`
  -- and `(k,l)=(j,i)`), `E[Xᵢ·Xⱼ·Xₖ·Xₗ] = 0`.
  have hvanish_offdiag : ∀ i j : ℕ, i ≠ j → ∀ k l : ℕ, k ≠ l → ¬ (k = i ∧ l = j) →
      ¬ (k = j ∧ l = i) → Exp (fun ω => X i ω * X j ω * X k ω * X l ω) P = 0 := by
    intro i j hij k l hkl hnkilj hnkjli
    rcases eq_or_ne k i with hki | hki
    · subst hki
      have hlj : l ≠ j := fun h => hnkilj ⟨rfl, h⟩
      have heq : (fun ω => X k ω * X j ω * X k ω * X l ω)
          = (fun ω => (X k ω) ^ 2 * X j ω * X l ω) := by funext ω; ring
      rw [heq]; exact hvanish_sq_mul k j l hlj.symm
    · rcases eq_or_ne k j with hkj | hkj
      · subst hkj
        have hli : l ≠ i := fun h => hnkjli ⟨rfl, h⟩
        have heq : (fun ω => X i ω * X k ω * X k ω * X l ω)
            = (fun ω => (X k ω) ^ 2 * X i ω * X l ω) := by funext ω; ring
        rw [heq]; exact hvanish_sq_mul k i l hli.symm
      · rcases eq_or_ne l i with hli | hli
        · subst hli
          have heq : (fun ω => X l ω * X j ω * X k ω * X l ω)
              = (fun ω => (X l ω) ^ 2 * X j ω * X k ω) := by funext ω; ring
          rw [heq]; exact hvanish_sq_mul l j k hkj.symm
        · rcases eq_or_ne l j with hlj | hlj
          · subst hlj
            have heq : (fun ω => X i ω * X l ω * X k ω * X l ω)
                = (fun ω => (X l ω) ^ 2 * X i ω * X k ω) := by funext ω; ring
            rw [heq]; exact hvanish_sq_mul l i k hki.symm
          · exact hcross1111 i j k l hij hki.symm hli.symm hkj.symm hlj.symm hkl
  -- `∑ₗ E[Xₚ²·Xq·Xₗ] = E[Xₚ²·Xq²]` (pull out the `l=q` term from `hvanish_sq_mul`).
  have hsum_l_general : ∀ p q n : ℕ, q ∈ Finset.range n →
      ∑ l ∈ Finset.range n, Exp (fun ω => (X p ω) ^ 2 * X q ω * X l ω) P
        = Exp (fun ω => (X p ω) ^ 2 * X q ω * X q ω) P := by
    intro p q n hq
    rw [← Finset.sum_erase_add _ _ hq]
    have hzero : ∑ l ∈ (Finset.range n).erase q,
        Exp (fun ω => (X p ω) ^ 2 * X q ω * X l ω) P = 0 :=
      Finset.sum_eq_zero fun l hl => hvanish_sq_mul p q l (Finset.mem_erase.mp hl).1.symm
    rw [hzero, zero_add]
  -- The inner double sum `∑ₖ∑ₗ E[Xᵢ·Xⱼ·Xₖ·Xₗ]` over `k,l ∈ range n`, bounded by `n·a` when
  -- `i=j` and by `2a` when `i≠j` (the book's "four pattern" expansion of `Sₙ⁴`, plus the fifth
  -- pattern noted above).
  have hinner : ∀ n i j : ℕ, i < n → j < n →
      HasFiniteExp (fun ω => ∑ k ∈ Finset.range n, ∑ l ∈ Finset.range n,
        X i ω * X j ω * X k ω * X l ω) P ∧
      Exp (fun ω => ∑ k ∈ Finset.range n, ∑ l ∈ Finset.range n,
        X i ω * X j ω * X k ω * X l ω) P ≤ (if i = j then (n : ℝ) * a else 2 * a) := by
    intro n i j hin hjn
    have hmem_i : i ∈ Finset.range n := Finset.mem_range.mpr hin
    have hmem_j : j ∈ Finset.range n := Finset.mem_range.mpr hjn
    have htermm : ∀ k l, Measurable (fun ω => X i ω * X j ω * X k ω * X l ω) := fun k l =>
      (((hXm i).mul (hXm j)).mul (hXm k)).mul (hXm l)
    have hinner_l : ∀ k, HasFiniteExp
        (fun ω => ∑ l ∈ Finset.range n, X i ω * X j ω * X k ω * X l ω) P ∧
        Exp (fun ω => ∑ l ∈ Finset.range n, X i ω * X j ω * X k ω * X l ω) P
          = ∑ l ∈ Finset.range n, Exp (fun ω => X i ω * X j ω * X k ω * X l ω) P := fun k =>
      exp_finset_sum (Finset.range n) (fun l _ => htermm k l) P (fun l _ => hterm_fin i j k l)
    have hinner_l_m : ∀ k, Measurable
        (fun ω => ∑ l ∈ Finset.range n, X i ω * X j ω * X k ω * X l ω) :=
      fun k => Finset.measurable_sum _ (fun l _ => htermm k l)
    obtain ⟨houter_fin, houter_exp⟩ := exp_finset_sum (Finset.range n)
      (fun k _ => hinner_l_m k) P (fun k _ => (hinner_l k).1)
    refine ⟨houter_fin, ?_⟩
    rw [houter_exp, Finset.sum_congr rfl (fun k _ => (hinner_l k).2)]
    by_cases hij : i = j
    · subst hij
      rw [if_pos rfl]
      have hsum_l : ∀ k, k ∈ Finset.range n →
          ∑ l ∈ Finset.range n, Exp (fun ω => X i ω * X i ω * X k ω * X l ω) P
            = Exp (fun ω => X i ω * X i ω * X k ω * X k ω) P := by
        intro k hk
        calc ∑ l ∈ Finset.range n, Exp (fun ω => X i ω * X i ω * X k ω * X l ω) P
            = ∑ l ∈ Finset.range n, Exp (fun ω => (X i ω) ^ 2 * X k ω * X l ω) P :=
              Finset.sum_congr rfl (fun l _ => by congr 1; funext ω; ring)
          _ = Exp (fun ω => (X i ω) ^ 2 * X k ω * X k ω) P := hsum_l_general i k n hk
          _ = Exp (fun ω => X i ω * X i ω * X k ω * X k ω) P := by congr 1; funext ω; ring
      calc ∑ k ∈ Finset.range n, ∑ l ∈ Finset.range n, Exp (fun ω => X i ω * X i ω * X k ω * X l ω) P
          = ∑ k ∈ Finset.range n, Exp (fun ω => X i ω * X i ω * X k ω * X k ω) P :=
            Finset.sum_congr rfl (fun k hk => hsum_l k hk)
        _ ≤ ∑ k ∈ Finset.range n, a := by
            apply Finset.sum_le_sum
            intro k _
            have heq2 : (fun ω => X i ω * X i ω * X k ω * X k ω)
                = (fun ω => (X i ω) ^ 2 * (X k ω) ^ 2) := by funext ω; ring
            rw [heq2]; exact (hsqsq i k).2
        _ = (n : ℝ) * a := by rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    · rw [if_neg hij]
      have hij' : i ≠ j := hij
      have hperk : ∀ k, k ∈ Finset.range n →
          ∑ l ∈ Finset.range n, Exp (fun ω => X i ω * X j ω * X k ω * X l ω) P ≤
            if k = i then a else if k = j then a else 0 := by
        intro k hk
        by_cases hki : k = i
        · rw [if_pos hki]
          subst hki
          calc ∑ l ∈ Finset.range n, Exp (fun ω => X k ω * X j ω * X k ω * X l ω) P
              = ∑ l ∈ Finset.range n, Exp (fun ω => (X k ω) ^ 2 * X j ω * X l ω) P :=
                Finset.sum_congr rfl (fun l _ => by congr 1; funext ω; ring)
            _ = Exp (fun ω => (X k ω) ^ 2 * X j ω * X j ω) P := hsum_l_general k j n hmem_j
            _ = Exp (fun ω => (X k ω) ^ 2 * (X j ω) ^ 2) P := by congr 1; funext ω; ring
            _ ≤ a := (hsqsq k j).2
        · rw [if_neg hki]
          by_cases hkj : k = j
          · rw [if_pos hkj]
            subst hkj
            calc ∑ l ∈ Finset.range n, Exp (fun ω => X i ω * X k ω * X k ω * X l ω) P
                = ∑ l ∈ Finset.range n, Exp (fun ω => (X k ω) ^ 2 * X i ω * X l ω) P :=
                  Finset.sum_congr rfl (fun l _ => by congr 1; funext ω; ring)
              _ = Exp (fun ω => (X k ω) ^ 2 * X i ω * X i ω) P := hsum_l_general k i n hmem_i
              _ = Exp (fun ω => (X k ω) ^ 2 * (X i ω) ^ 2) P := by congr 1; funext ω; ring
              _ ≤ a := (hsqsq k i).2
          · rw [if_neg hkj]
            have hz : ∑ l ∈ Finset.range n, Exp (fun ω => X i ω * X j ω * X k ω * X l ω) P = 0 := by
              apply Finset.sum_eq_zero
              intro l _
              by_cases hlk : l = k
              · subst hlk
                have heq : (fun ω => X i ω * X j ω * X l ω * X l ω)
                    = (fun ω => X i ω * X j ω * (X l ω) ^ 2) := by funext ω; ring
                rw [heq]; exact hvanish_ij_diag i j hij' l
              · have hlk' : l ≠ k := hlk
                exact hvanish_offdiag i j hij' k l hlk'.symm (fun h => hki h.1) (fun h => hkj h.1)
            rw [hz]
      calc ∑ k ∈ Finset.range n, ∑ l ∈ Finset.range n, Exp (fun ω => X i ω * X j ω * X k ω * X l ω) P
          ≤ ∑ k ∈ Finset.range n, (if k = i then a else if k = j then a else 0) :=
            Finset.sum_le_sum hperk
        _ ≤ 2 * a := by
            rw [← Finset.sum_erase_add _ _ hmem_i]
            have hjmem' : j ∈ (Finset.range n).erase i := Finset.mem_erase.mpr ⟨hij'.symm, hmem_j⟩
            rw [← Finset.sum_erase_add _ _ hjmem']
            have hrest0 : ∑ k ∈ ((Finset.range n).erase i).erase j,
                (if k = i then a else if k = j then a else (0:ℝ)) = 0 :=
              Finset.sum_eq_zero fun k hk => by
                have h1 := Finset.mem_erase.mp hk
                have h2 := Finset.mem_erase.mp h1.2
                rw [if_neg h2.1, if_neg h1.1]
            have hgi : (if i = i then a else if i = j then a else (0:ℝ)) = a := if_pos rfl
            have hgj : (if j = i then a else if j = j then a else (0:ℝ)) = a := by
              rw [if_neg hij'.symm, if_pos rfl]
            rw [hrest0, hgi, hgj]
            linarith
  -- Pointwise: `Sₙ⁴ = ∑ᵢ∑ⱼ∑ₖ∑ₗ XᵢXⱼXₖXₗ`.
  have hpointwise : ∀ n ω, (∑ i ∈ Finset.range n, X i ω) ^ 4
      = ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n, ∑ k ∈ Finset.range n, ∑ l ∈ Finset.range n,
          X i ω * X j ω * X k ω * X l ω := by
    intro n ω
    set S : ℝ := ∑ i ∈ Finset.range n, X i ω with hSdef
    have h4 : (∑ i ∈ Finset.range n, X i ω) ^ 4 = S * (S * (S * S)) := by rw [hSdef]; ring
    have step1 : S * (S * (S * S)) = ∑ i ∈ Finset.range n, X i ω * (S * (S * S)) := by
      rw [hSdef]; exact Finset.sum_mul _ _ _
    have step2 : ∀ i, X i ω * (S * (S * S))
        = ∑ j ∈ Finset.range n, X i ω * X j ω * (S * S) := by
      intro i
      have e1 : X i ω * (S * (S * S)) = (X i ω * S) * (S * S) := by ring
      have e2 : X i ω * S = ∑ j ∈ Finset.range n, X i ω * X j ω := by
        rw [hSdef]; exact Finset.mul_sum _ _ _
      rw [e1, e2, Finset.sum_mul]
    have step3 : ∀ i j, X i ω * X j ω * (S * S) = ∑ k ∈ Finset.range n, X i ω * X j ω * X k ω * S := by
      intro i j
      have e1 : X i ω * X j ω * (S * S) = (X i ω * X j ω * S) * S := by ring
      have e2 : X i ω * X j ω * S = ∑ k ∈ Finset.range n, X i ω * X j ω * X k ω := by
        rw [hSdef]; exact Finset.mul_sum _ _ _
      rw [e1, e2, Finset.sum_mul]
    have step4 : ∀ i j k, X i ω * X j ω * X k ω * S
        = ∑ l ∈ Finset.range n, X i ω * X j ω * X k ω * X l ω := by
      intro i j k
      rw [hSdef]; exact Finset.mul_sum _ _ _
    rw [h4, step1]
    refine Finset.sum_congr rfl (fun i _ => ?_)
    rw [step2]
    refine Finset.sum_congr rfl (fun j _ => ?_)
    rw [step3]
    refine Finset.sum_congr rfl (fun k _ => ?_)
    rw [step4]
  -- `E[Sₙ⁴] ≤ 3·a·n²`, assembled from `hinner` via two more applications of `exp_finset_sum`.
  have hmoment4 : ∀ n, HasFiniteExp (fun ω => (∑ i ∈ Finset.range n, X i ω) ^ 4) P ∧
      Exp (fun ω => (∑ i ∈ Finset.range n, X i ω) ^ 4) P ≤ 3 * a * (n : ℝ) ^ 2 := by
    intro n
    have heq : (fun ω => (∑ i ∈ Finset.range n, X i ω) ^ 4)
        = (fun ω => ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n, ∑ k ∈ Finset.range n,
            ∑ l ∈ Finset.range n, X i ω * X j ω * X k ω * X l ω) := funext (hpointwise n)
    rw [heq]
    have hterm_m : ∀ i j k l, Measurable (fun ω => X i ω * X j ω * X k ω * X l ω) := fun i j k l =>
      (((hXm i).mul (hXm j)).mul (hXm k)).mul (hXm l)
    have hjkl_m : ∀ i j, Measurable (fun ω => ∑ k ∈ Finset.range n, ∑ l ∈ Finset.range n,
        X i ω * X j ω * X k ω * X l ω) := fun i j =>
      Finset.measurable_sum _ (fun k _ => Finset.measurable_sum _ (fun l _ => hterm_m i j k l))
    have houter_j : ∀ i, i < n →
        HasFiniteExp (fun ω => ∑ j ∈ Finset.range n, ∑ k ∈ Finset.range n, ∑ l ∈ Finset.range n,
          X i ω * X j ω * X k ω * X l ω) P ∧
        Exp (fun ω => ∑ j ∈ Finset.range n, ∑ k ∈ Finset.range n, ∑ l ∈ Finset.range n,
          X i ω * X j ω * X k ω * X l ω) P
            ≤ ∑ j ∈ Finset.range n, (if i = j then (n : ℝ) * a else 2 * a) := by
      intro i hin
      obtain ⟨hfin, hexp⟩ := exp_finset_sum (Finset.range n) (fun j _ => hjkl_m i j) P
        (fun j hj => (hinner n i j hin (Finset.mem_range.mp hj)).1)
      refine ⟨hfin, ?_⟩
      rw [hexp]
      exact Finset.sum_le_sum (fun j hj => (hinner n i j hin (Finset.mem_range.mp hj)).2)
    have hj_m : ∀ i, Measurable (fun ω => ∑ j ∈ Finset.range n, ∑ k ∈ Finset.range n,
        ∑ l ∈ Finset.range n, X i ω * X j ω * X k ω * X l ω) :=
      fun i => Finset.measurable_sum _ (fun j _ => hjkl_m i j)
    obtain ⟨houterfin, houterexp⟩ := exp_finset_sum (Finset.range n)
      (fun i hi => hj_m i) P (fun i hi => (houter_j i (Finset.mem_range.mp hi)).1)
    refine ⟨houterfin, ?_⟩
    rw [houterexp]
    have hn_ge1_or_eq0 : ∀ i, i ∈ Finset.range n →
        ∑ j ∈ Finset.range n, (if i = j then (n : ℝ) * a else 2 * a) ≤ 3 * a * n := by
      intro i hi
      rw [← Finset.sum_erase_add _ _ hi]
      have hn_ge1 : 1 ≤ n := by
        have := Finset.mem_range.mp hi; omega
      have hcard : ((Finset.range n).erase i).card = n - 1 := by
        rw [Finset.card_erase_of_mem hi, Finset.card_range]
      have hrest_eq0 : ∑ j ∈ (Finset.range n).erase i, (if i = j then (n : ℝ) * a else 2 * a)
          = ∑ _j ∈ (Finset.range n).erase i, (2 * a) :=
        Finset.sum_congr rfl (fun j hj => if_neg (Finset.mem_erase.mp hj).1.symm)
      have hrest_eq : ∑ j ∈ (Finset.range n).erase i, (if i = j then (n : ℝ) * a else 2 * a)
          = ((Finset.range n).erase i).card * (2 * a) := by
        rw [hrest_eq0, Finset.sum_const, nsmul_eq_mul]
      rw [hrest_eq, hcard, if_pos rfl]
      have hcardR : ((n - 1 : ℕ) : ℝ) = (n : ℝ) - 1 := by
        rw [Nat.cast_sub hn_ge1, Nat.cast_one]
      rw [hcardR]
      nlinarith [ha0]
    calc ∑ i ∈ Finset.range n, Exp (fun ω => ∑ j ∈ Finset.range n, ∑ k ∈ Finset.range n,
          ∑ l ∈ Finset.range n, X i ω * X j ω * X k ω * X l ω) P
        ≤ ∑ i ∈ Finset.range n, ∑ j ∈ Finset.range n, (if i = j then (n : ℝ) * a else 2 * a) :=
          Finset.sum_le_sum (fun i hi => (houter_j i (Finset.mem_range.mp hi)).2)
      _ ≤ ∑ i ∈ Finset.range n, 3 * a * n := Finset.sum_le_sum hn_ge1_or_eq0
      _ = 3 * a * (n : ℝ) ^ 2 := by
          rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul]; ring
  -- `ε ≤ |y| ↔ ε⁴ ≤ y⁴`, for `ε > 0` — the 4th-power analogue of `chebyshev_inequality`'s
  -- `sq_le_sq`-based set-equality step.
  apply converges_as_of_summable (fun n => (Finset.measurable_sum _ (fun i _ => hXm i)).div_const
    (n : ℝ)) measurable_const P
  intro ε hε
  have hquartic_iff : ∀ y : ℝ, ε ≤ |y| ↔ ε ^ 4 ≤ y ^ 4 := by
    intro y
    have hy4 : |y| ^ 4 = y ^ 4 := by
      calc |y| ^ 4 = (|y| ^ 2) ^ 2 := by ring
        _ = (y ^ 2) ^ 2 := by rw [sq_abs]
        _ = y ^ 4 := by ring
    rw [← hy4]
    exact (pow_le_pow_iff_left₀ hε.le (abs_nonneg y) (by norm_num)).symm
  -- The Markov-based bound `𝐏(|Sₙ/n|≥ε) ≤ 3a/(n²ε⁴)`, for every `n` (trivially `0 ≤ 0` at
  -- `n = 0`, where `Sₙ/n` is the constant `0`).
  have hbound : ∀ n : ℕ,
      (P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / n|}).toReal ≤ 3 * a / ((n : ℝ) ^ 2 * ε ^ 4) := by
    intro n
    rcases Nat.eq_zero_or_pos n with hn0 | hn1
    · subst hn0
      have hempty : {ω : Ω | ε ≤ |(∑ i ∈ Finset.range 0, X i ω) / (0 : ℕ)|} = ∅ := by
        ext ω; simp only [mem_setOf_eq, Finset.range_zero, Finset.sum_empty, Nat.cast_zero,
          div_zero, abs_zero, mem_empty_iff_false, iff_false]
        linarith
      rw [hempty]; simp
    · have hnR : (0 : ℝ) < n := by exact_mod_cast hn1
      have hset : {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / n|}
          = {ω | (ε * n) ^ 4 ≤ (∑ i ∈ Finset.range n, X i ω) ^ 4} := by
        ext ω
        simp only [mem_setOf_eq, hquartic_iff]
        rw [div_pow, le_div_iff₀ (by positivity : (0 : ℝ) < (n : ℝ) ^ 4), mul_pow]
      rw [hset]
      have hSm4 : Measurable (fun ω => (∑ i ∈ Finset.range n, X i ω) ^ 4) :=
        (Finset.measurable_sum _ (fun i _ => hXm i)).pow_const 4
      have hSnn4 : ∀ ω, 0 ≤ (∑ i ∈ Finset.range n, X i ω) ^ 4 := fun ω => by positivity
      have hmark := markov_inequality hSm4 hSnn4 P (hmoment4 n).1
        (α := (ε * (n : ℝ)) ^ 4) (by positivity)
      refine hmark.trans ?_
      have hn4pos : (0 : ℝ) < (n : ℝ) ^ 2 * ε ^ 4 := by positivity
      have heps4pos : (0 : ℝ) < (ε * (n : ℝ)) ^ 4 := by positivity
      rw [div_le_div_iff₀ heps4pos hn4pos]
      have h2 := (hmoment4 n).2
      calc Exp (fun ω => (∑ i ∈ Finset.range n, X i ω) ^ 4) P * ((n : ℝ) ^ 2 * ε ^ 4)
          ≤ (3 * a * (n : ℝ) ^ 2) * ((n : ℝ) ^ 2 * ε ^ 4) :=
            mul_le_mul_of_nonneg_right h2 (by positivity)
        _ = 3 * a * (ε * (n : ℝ)) ^ 4 := by ring
  -- Summability, via the classical `p=2` series: `∑ₙ 3a/(n²ε⁴) < ∞`.
  have hsummable : Summable (fun n : ℕ => 3 * a / ((n : ℝ) ^ 2 * ε ^ 4)) := by
    have heq : (fun n : ℕ => 3 * a / ((n : ℝ) ^ 2 * ε ^ 4))
        = fun n : ℕ => (3 * a / ε ^ 4) * ((n : ℝ) ^ 2)⁻¹ := by
      funext n; field_simp
    rw [heq]
    exact (Real.summable_nat_pow_inv.mpr (by norm_num)).mul_left _
  simp only [sub_zero]
  have hofReal : ∀ n : ℕ, P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / (n : ℝ)|}
      ≤ ENNReal.ofReal (3 * a / ((n : ℝ) ^ 2 * ε ^ 4)) := by
    intro n
    rw [← ENNReal.ofReal_toReal (measure_ne_top P _)]
    exact ENNReal.ofReal_le_ofReal (hbound n)
  have hle : ∑' n : ℕ, P {ω | ε ≤ |(∑ i ∈ Finset.range n, X i ω) / (n : ℝ)|}
      ≤ ∑' n : ℕ, ENNReal.ofReal (3 * a / ((n : ℝ) ^ 2 * ε ^ 4)) := ENNReal.tsum_le_tsum hofReal
  have heqtop : ∑' n : ℕ, ENNReal.ofReal (3 * a / ((n : ℝ) ^ 2 * ε ^ 4))
      = ENNReal.ofReal (∑' n : ℕ, 3 * a / ((n : ℝ) ^ 2 * ε ^ 4)) :=
    (ENNReal.ofReal_tsum_of_nonneg (fun n => by positivity) hsummable).symm
  exact ne_top_of_le_ne_top (heqtop ▸ ENNReal.ofReal_ne_top) hle
