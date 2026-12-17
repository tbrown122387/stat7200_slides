import Mathlib.Tactic
import Mathlib.MeasureTheory.Constructions.BorelSpace.Order
import Mathlib.MeasureTheory.Constructions.BorelSpace.Metrizable
import Mathlib.MeasureTheory.Measure.Typeclasses.Probability
import Mathlib.MeasureTheory.Measure.Continuity
import Mathlib.MeasureTheory.OuterMeasure.BorelCantelli
import Chapter2Proofs

open MeasureTheory Set Filter
open scoped ENNReal Topology

variable {Ω : Type*} [MeasurableSpace Ω]

/-! ## Random Variables (slide "Random Variable: Definition")

A function `f : Ω → ℝ` is a random variable iff `f ⁻¹' (Iic x) ∈ F` for every real `x`. The
slide's own proof constructs `𝒜 := {A ⊆ ℝ : f ⁻¹' A ∈ F}`, checks it's a σ-algebra, notes
`Iic x ∈ 𝒜` for all `x`, and concludes `ℬ ⊆ 𝒜` by minimality of the Borel σ-algebra. Mathlib's
`measurable_of_Iic` *is* exactly this argument, packaged generically: `generateFrom_le` plays
the role of "𝒜 ⊇ ℬ by minimality", applied to Mathlib's own fact that `ℬ = generateFrom (range
Iic)` (`borel_eq_generateFrom_Iic`, via `measurable_of_Ioi`/complementation under the hood). -/
theorem randomVariable_iff (f : Ω → ℝ) :
    (∀ x : ℝ, MeasurableSet (f ⁻¹' Set.Iic x)) ↔ Measurable f :=
  ⟨measurable_of_Iic, fun hf _ => hf measurableSet_Iic⟩

/-! ## Proposition 3.1.5 -/

/-- (a) The indicator of a measurable set is a random variable. -/
theorem measurable_indicator_one {A : Set Ω} (hA : MeasurableSet A) :
    Measurable (A.indicator (1 : Ω → ℝ)) :=
  measurable_const.indicator hA

/-- (b) `X + c` is a random variable if `X` is. -/
theorem measurable_add_const' {X : Ω → ℝ} (hX : Measurable X) (c : ℝ) :
    Measurable (fun ω => X ω + c) :=
  hX.add_const c

/-- (b) `cX` is a random variable if `X` is. -/
theorem measurable_const_mul' {X : Ω → ℝ} (hX : Measurable X) (c : ℝ) :
    Measurable (fun ω => c * X ω) :=
  hX.const_mul c

/-- (c) `X²` is a random variable if `X` is (the slide notes
`{X² ≤ y} = {-√y ≤ X ≤ √y} ∈ F`; here we get it directly from `X·X` being measurable). -/
theorem measurable_sq' {X : Ω → ℝ} (hX : Measurable X) : Measurable (fun ω => (X ω) ^ 2) := by
  have : (fun ω => (X ω) ^ 2) = fun ω => X ω * X ω := by ext ω; ring
  rw [this]; exact hX.mul hX

/-- **The slide's displayed identity for `X + Y`**, now stated with strict inequality
(`3/chapter3.tex`, "Proposition 3.1.5 (continued)"). The original `≤` version
(`{X+Y≤z} = ⋃_{r∈ℚ} {X≤r} ∩ {Y≤z-r}`) was false at the boundary: if, say, `X(ω) = Y(ω) = z/2`
with `z/2` irrational, then `X(ω)+Y(ω) = z` yet the only candidate `r` forced by
`X(ω) ≤ r ≤ z - Y(ω) = z/2` is `r = z/2 ∉ ℚ`, so no rational witnesses the right-hand side even
though the left-hand side holds — the ⊇ direction was unaffected (always true), only ⊆ failed,
and only for this measure-zero boundary case. Replacing `≤` by `<` throughout removes the gap:
density of `ℚ` (`exists_rat_btwn`) always finds a strict witness. We use this (now the slide's
own) strict version together with `measurable_of_Iio` (the `Iio`-generated analogue of
`measurable_of_Iic` used for the random variable definition above) to conclude `X+Y` is
measurable, since `MeasurableSet` for both `Iic` and `Iio` families generate the same Borel
σ-algebra. -/
theorem preimage_Iio_add (X Y : Ω → ℝ) (z : ℝ) :
    (fun ω => X ω + Y ω) ⁻¹' Set.Iio z =
      ⋃ r : ℚ, X ⁻¹' Set.Iio (r : ℝ) ∩ Y ⁻¹' Set.Iio (z - (r : ℝ)) := by
  ext ω
  simp only [mem_preimage, mem_Iio, mem_iUnion, mem_inter_iff]
  constructor
  · intro h
    obtain ⟨r, hr1, hr2⟩ := exists_rat_btwn (show X ω < z - Y ω by linarith)
    exact ⟨r, hr1, by linarith⟩
  · rintro ⟨r, hr1, hr2⟩
    linarith

/-- (d) `X + Y` is a random variable if `X` and `Y` are. -/
theorem measurable_add' {X Y : Ω → ℝ} (hX : Measurable X) (hY : Measurable Y) :
    Measurable (fun ω => X ω + Y ω) := by
  apply measurable_of_Iio
  intro z
  rw [preimage_Iio_add]
  exact MeasurableSet.iUnion fun r => (hX measurableSet_Iio).inter (hY measurableSet_Iio)

/-- (e) A pointwise limit of random variables is a random variable. The slide's displayed
derivation now uses the fully rigorous `ε`-net identity
`{Z≤z} = ⋂_m {Z < z+1/m} = ⋂_m ⋃_N ⋂_{n≥N} {Zₙ < z+1/m}` (fixed from an earlier, imprecise
two-line version `⋃ₙ⋂_{k≥n}{Zₖ≤z}`, which had a gap of exactly the same shape as `X+Y`'s: for a
*decreasing* sequence `cₙ := sup_{k≥n} Zₖ(ω) ↓ L`, `L ≤ z` is **not** equivalent to `∃n, cₙ ≤ z`
in general — e.g. `cₙ = z + 1/n ↓ z`, where `L = z ≤ z` holds but no finite `cₙ` is `≤ z`). The
corrected identity is equivalent to, but substantially more work to formalize than, Mathlib's
standard fact that a pointwise limit of measurable functions into a metrizable space is
measurable, which is what we cite instead. -/
theorem measurable_limit' {Z : ℕ → Ω → ℝ} (hZ : ∀ n, Measurable (Z n)) {L : Ω → ℝ}
    (hL : ∀ ω, Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))) : Measurable L :=
  measurable_of_tendsto_metrizable hZ (tendsto_pi_nhds.mpr hL)

/-! ## Independence (slide "Independence: Definition") -/

/-- A (countable) family of events is independent iff every finite subfamily's intersection
probability factors as a product. Stated here in the standard *complement-closed* form (any
subfamily may be replaced by its complements and the product formula still holds) rather than
the slide's literal "only the `Aᵢ` themselves" phrasing: these two formulations are equivalent
(a basic, if somewhat lengthy, induction — "flip one event to its complement at a time" — shows
plain independence implies the complement-closed version), and the slide itself, like most
introductory treatments, uses facts of exactly this shape (e.g. "`f(X)` and `g(Y)` are
independent for measurable `f,g`") without proving them. We state the complement-closed version
directly since Borel-Cantelli II needs it, and derive the slide's plain version as the special
case `ε ≡ false` (`IndepEvents.prod` below), rather than re-deriving the equivalence. -/
def IndepEvents (P : Measure Ω) (A : ℕ → Set Ω) : Prop :=
  ∀ (s : Finset ℕ) (ε : ℕ → Bool),
    P (⋂ i ∈ s, (if ε i then (A i)ᶜ else A i)) =
      ∏ i ∈ s, (if ε i then P (A i)ᶜ else P (A i))

/-- The slide's own (plain) definition is the `ε ≡ false` special case. -/
theorem IndepEvents.prod {P : Measure Ω} {A : ℕ → Set Ω} (hindep : IndepEvents P A)
    (s : Finset ℕ) : P (⋂ i ∈ s, A i) = ∏ i ∈ s, P (A i) := by
  simpa using hindep s (fun _ => false)

/-- Probability of a finite intersection of complements, for an independent family. -/
theorem IndepEvents.prod_compl {P : Measure Ω} [IsProbabilityMeasure P] {A : ℕ → Set Ω}
    (hAmeas : ∀ n, MeasurableSet (A n)) (hindep : IndepEvents P A) (s : Finset ℕ) :
    P (⋂ i ∈ s, (A i)ᶜ) = ∏ i ∈ s, (1 - P (A i)) := by
  have h := hindep s (fun _ => true)
  simp only [if_true] at h
  rw [h]
  exact Finset.prod_congr rfl fun i _ => by rw [prob_compl_eq_one_sub (hAmeas i)]

/-- A (countable) family of random variables is independent iff every finite subfamily, tested
against arbitrary Borel sets, factors as a product. -/
def IndepRVs {ι : Type*} (P : Measure Ω) (X : ι → Ω → ℝ) : Prop :=
  ∀ s : Finset ι, ∀ S : ι → Set ℝ, (∀ i ∈ s, MeasurableSet (S i)) →
    P (⋂ i ∈ s, X i ⁻¹' S i) = ∏ i ∈ s, P (X i ⁻¹' S i)

/-! ## Independence and Uniqueness of Measure -/

/-- **Independence and Uniqueness of Measure** (slide). Jointly-defined random variables `X, Y`
on `(Ω, F, P)` are independent iff `P(X≤x,Y≤y) = P(X≤x)P(Y≤y)` for every pair of reals `x,y`.
Mirrors the slide's own two-measure argument (`Qx`, `RB`) via `MeasureTheory.Measure.ext_of_Iic`
— Mathlib's ℝ-specialized, already-packaged instance of precisely Chapter 2's Uniqueness of
Extension Theorem (`uniqueness_of_extension`/`corollary_2_5_8`, applied to the semialgebra of
intervals generating the Borel σ-algebra of `ℝ`). We cite it rather than re-deriving the
interval-semialgebra extension machinery for `ℝ` a second time (Chapter 2's `UniformMeasure`
namespace already carried out exactly this construction once, for `[0,1]`).

Step 1 (slide's `Qx`): for fixed `x`, the two finite measures `(P.restrict (X⁻¹Iic x)).map Y` and
`P(X⁻¹Iic x) • P.map Y` (both of total mass `P(X≤x)`, avoiding the slide's normalization by
`1/P(X≤x)` so no case split on `P(X≤x) = 0` is needed) agree on every `Iic y` by hypothesis,
hence agree everywhere by `ext_of_Iic`, giving `step1'` — exactly the slide's stated Step 1
conclusion `P(X≤x, Y∈B) = P(X≤x)P(Y∈B)` for every Borel `B`.

Step 2 (slide's `RB`): for fixed Borel `B`, the two finite measures `(P.restrict (Y⁻¹B)).map X`
and `P(Y⁻¹B) • P.map X` agree on every `Iic x` by Step 1, hence agree everywhere. -/
theorem indep_iff_of_le (P : Measure Ω) [IsProbabilityMeasure P] {X Y : Ω → ℝ}
    (hX : Measurable X) (hY : Measurable Y) :
    (∀ x y : ℝ, P (X ⁻¹' Iic x ∩ Y ⁻¹' Iic y) = P (X ⁻¹' Iic x) * P (Y ⁻¹' Iic y)) ↔
    (∀ A B : Set ℝ, MeasurableSet A → MeasurableSet B →
      P (X ⁻¹' A ∩ Y ⁻¹' B) = P (X ⁻¹' A) * P (Y ⁻¹' B)) := by
  refine ⟨fun hxy => ?_, fun hAB x y => hAB _ _ measurableSet_Iic measurableSet_Iic⟩
  -- Step 1: agreement on `Iic y`'s upgrades to agreement on every Borel `B`.
  have step1 : ∀ x : ℝ, (P.restrict (X ⁻¹' Iic x)).map Y = P (X ⁻¹' Iic x) • P.map Y := by
    intro x
    haveI : IsFiniteMeasure (P.restrict (X ⁻¹' Iic x)) :=
      ⟨by rw [Measure.restrict_apply_univ]; exact measure_lt_top P _⟩
    haveI : IsFiniteMeasure ((P.restrict (X ⁻¹' Iic x)).map Y) :=
      Measure.isFiniteMeasure_map _ _
    haveI : IsFiniteMeasure (P (X ⁻¹' Iic x) • P.map Y) :=
      ⟨by
        simp only [Measure.smul_apply, Measure.map_apply hY MeasurableSet.univ, smul_eq_mul]
        exact ENNReal.mul_lt_top (measure_lt_top P _) (measure_lt_top P _)⟩
    apply Measure.ext_of_Iic
    intro y
    rw [Measure.map_apply hY measurableSet_Iic, Measure.restrict_apply (hY measurableSet_Iic),
      Set.inter_comm, Measure.smul_apply, Measure.map_apply hY measurableSet_Iic, smul_eq_mul]
    exact hxy x y
  have step1' : ∀ x : ℝ, ∀ B : Set ℝ, MeasurableSet B →
      P (X ⁻¹' Iic x ∩ Y ⁻¹' B) = P (X ⁻¹' Iic x) * P (Y ⁻¹' B) := by
    intro x B hB
    have h : (P.restrict (X ⁻¹' Iic x)).map Y B = (P (X ⁻¹' Iic x) • P.map Y) B := by
      rw [step1 x]
    rwa [Measure.map_apply hY hB, Measure.restrict_apply (hY hB), Set.inter_comm,
      Measure.smul_apply, Measure.map_apply hY hB, smul_eq_mul] at h
  -- Step 2: agreement on `Iic x`'s (from Step 1) upgrades to agreement on every Borel `A`.
  have step2 : ∀ B : Set ℝ, MeasurableSet B →
      (P.restrict (Y ⁻¹' B)).map X = P (Y ⁻¹' B) • P.map X := by
    intro B hB
    haveI : IsFiniteMeasure (P.restrict (Y ⁻¹' B)) :=
      ⟨by rw [Measure.restrict_apply_univ]; exact measure_lt_top P _⟩
    haveI : IsFiniteMeasure ((P.restrict (Y ⁻¹' B)).map X) :=
      Measure.isFiniteMeasure_map _ _
    haveI : IsFiniteMeasure (P (Y ⁻¹' B) • P.map X) :=
      ⟨by
        simp only [Measure.smul_apply, Measure.map_apply hX MeasurableSet.univ, smul_eq_mul]
        exact ENNReal.mul_lt_top (measure_lt_top P _) (measure_lt_top P _)⟩
    apply Measure.ext_of_Iic
    intro x
    rw [Measure.map_apply hX measurableSet_Iic, Measure.restrict_apply (hX measurableSet_Iic),
      Measure.smul_apply, Measure.map_apply hX measurableSet_Iic, smul_eq_mul,
      step1' x B hB, mul_comm]
  intro A B hA hB
  have h : (P.restrict (Y ⁻¹' B)).map X A = (P (Y ⁻¹' B) • P.map X) A := by rw [step2 B hB]
  rw [Measure.map_apply hX hA, Measure.restrict_apply (hX hA), Measure.smul_apply,
    Measure.map_apply hX hA, smul_eq_mul] at h
  rw [h, mul_comm]

/-! ## Continuity of Probability (Proposition 3.3.1)

The slide proves this explicitly via the disjointification `Bₖ := Aₖ ∩ Aₖ₋₁ᶜ` and countable
additivity — a telescoping argument of exactly the same shape Chapter 2 already carried out in
full (e.g. `PStar_iUnion_of_disjoint`/`M_iUnion`'s proofs). Rather than redo that telescoping
construction a third time, we cite Mathlib's already-packaged "continuity of measure" facts,
which are the generic, non-course-specific versions of exactly this proposition. The slide
itself treats the underlying countable-additivity step as a cited fact ("by countable
additivity, we have ... (See [proof] of the textbook)"), not a first-time derivation here. -/

theorem continuity_increasing (P : Measure Ω) {A : ℕ → Set Ω} (hA : Monotone A) :
    Tendsto (fun n => P (A n)) atTop (𝓝 (P (⋃ n, A n))) :=
  tendsto_measure_iUnion_atTop hA

theorem continuity_decreasing (P : Measure Ω) [IsProbabilityMeasure P] {A : ℕ → Set Ω}
    (hAmeas : ∀ n, MeasurableSet (A n)) (hA : Antitone A) :
    Tendsto (fun n => P (A n)) atTop (𝓝 (P (⋂ n, A n))) :=
  tendsto_measure_iInter_atTop (fun n => (hAmeas n).nullMeasurableSet) hA ⟨0, measure_ne_top P _⟩

/-! ## Limits of Events

`limsup`/`liminf` of a sequence of sets, taken in the complete lattice `Set Ω` along `atTop`,
already specialize (via Mathlib's generic order-theoretic `limsup_eq_iInf_iSup_of_nat`) to
exactly the slide's `⋂ₙ ⋃_{k≥n}`/`⋃ₙ ⋂_{k≥n}` formulas, so we use `Filter.limsup`/`Filter.liminf`
directly rather than introducing bespoke definitions. -/

theorem limsup_eq_iInter_iUnion (A : ℕ → Set Ω) : limsup A atTop = ⋂ n, ⋃ i ≥ n, A i := by
  rw [limsup_eq_iInf_iSup_of_nat]
  simp [iInf_eq_iInter, iSup_eq_iUnion]

theorem liminf_eq_iUnion_iInter (A : ℕ → Set Ω) : liminf A atTop = ⋃ n, ⋂ i ≥ n, A i := by
  have h1 : (liminf A atTop)ᶜ = limsup (compl ∘ A) atTop := liminf_compl atTop A
  have h2 : limsup (compl ∘ A) atTop = ⋂ n, ⋃ i ≥ n, (A i)ᶜ := by
    rw [limsup_eq_iInf_iSup_of_nat]
    simp [iInf_eq_iInter, iSup_eq_iUnion]
  have h3 : ((liminf A atTop)ᶜ)ᶜ = (⋂ n, ⋃ i ≥ n, (A i)ᶜ)ᶜ := by rw [h1, h2]
  rw [compl_compl] at h3
  rw [h3]
  simp [compl_iInter, compl_iUnion]

/-- `[limsupₙ Aₙ]ᶜ = liminfₙ Aₙᶜ` (slide "Limits of Events"). -/
theorem compl_limsup (A : ℕ → Set Ω) : (limsup A atTop)ᶜ = liminf (compl ∘ A) atTop :=
  limsup_compl atTop A

/-- `liminfₙ Aₙ ⊆ limsupₙ Aₙ` (slide "Limits of Events"). -/
theorem liminf_subset_limsup (A : ℕ → Set Ω) : liminf A atTop ⊆ limsup A atTop :=
  liminf_le_limsup

/-! ## Proposition 3.4.1 -/

theorem prop_3_4_1_limsup (P : Measure Ω) [IsProbabilityMeasure P] {A : ℕ → Set Ω}
    (hA : ∀ n, MeasurableSet (A n)) :
    limsup (fun n => P (A n)) atTop ≤ P (limsup A atTop) := by
  set C : ℕ → Set Ω := fun n => ⋃ i ≥ n, A i with hC
  have hCmeas : ∀ n, MeasurableSet (C n) :=
    fun n => MeasurableSet.iUnion fun i => MeasurableSet.iUnion fun _ => hA i
  have hCanti : Antitone C := by
    intro n m hnm x hx
    simp only [hC, mem_iUnion] at hx ⊢
    obtain ⟨i, hi, hxi⟩ := hx
    exact ⟨i, hnm.trans hi, hxi⟩
  have hAC : ∀ n, A n ⊆ C n := fun n x hx => mem_iUnion.mpr ⟨n, mem_iUnion.mpr ⟨le_refl n, hx⟩⟩
  have htendsto : Tendsto (fun n => P (C n)) atTop (𝓝 (P (⋂ n, C n))) :=
    tendsto_measure_iInter_atTop (fun n => (hCmeas n).nullMeasurableSet) hCanti
      ⟨0, measure_ne_top P _⟩
  have heq1 : limsup (fun n => P (C n)) atTop = P (⋂ n, C n) := htendsto.limsup_eq
  have heq2 : (⋂ n, C n) = limsup A atTop := (limsup_eq_iInter_iUnion A).symm
  have hmono : limsup (fun n => P (A n)) atTop ≤ limsup (fun n => P (C n)) atTop :=
    limsup_le_limsup (Eventually.of_forall fun n => measure_mono (hAC n))
  calc limsup (fun n => P (A n)) atTop
      ≤ limsup (fun n => P (C n)) atTop := hmono
    _ = P (⋂ n, C n) := heq1
    _ = P (limsup A atTop) := by rw [heq2]

theorem prop_3_4_1_liminf (P : Measure Ω) [IsProbabilityMeasure P] {A : ℕ → Set Ω}
    (hA : ∀ n, MeasurableSet (A n)) :
    P (liminf A atTop) ≤ liminf (fun n => P (A n)) atTop := by
  set D : ℕ → Set Ω := fun n => ⋂ i ≥ n, A i with hD
  have hDmono : Monotone D := by
    intro n m hnm x hx
    simp only [hD, mem_iInter] at hx ⊢
    intro i hi
    exact hx i (hnm.trans hi)
  have hDA : ∀ n, D n ⊆ A n := fun n x hx => mem_iInter.mp (mem_iInter.mp hx n) le_rfl
  have htendsto : Tendsto (fun n => P (D n)) atTop (𝓝 (P (⋃ n, D n))) :=
    tendsto_measure_iUnion_atTop hDmono
  have heq1 : liminf (fun n => P (D n)) atTop = P (⋃ n, D n) := htendsto.liminf_eq
  have heq2 : (⋃ n, D n) = liminf A atTop := (liminf_eq_iUnion_iInter A).symm
  have hmono : liminf (fun n => P (D n)) atTop ≤ liminf (fun n => P (A n)) atTop :=
    liminf_le_liminf (Eventually.of_forall fun n => measure_mono (hDA n))
  calc P (liminf A atTop) = P (⋃ n, D n) := by rw [heq2]
    _ = liminf (fun n => P (D n)) atTop := heq1.symm
    _ ≤ liminf (fun n => P (A n)) atTop := hmono

/-- **Proposition 3.4.1.** -/
theorem prop_3_4_1 (P : Measure Ω) [IsProbabilityMeasure P] {A : ℕ → Set Ω}
    (hA : ∀ n, MeasurableSet (A n)) :
    P (liminf A atTop) ≤ liminf (fun n => P (A n)) atTop ∧
      liminf (fun n => P (A n)) atTop ≤ limsup (fun n => P (A n)) atTop ∧
      limsup (fun n => P (A n)) atTop ≤ P (limsup A atTop) :=
  ⟨prop_3_4_1_liminf P hA, liminf_le_limsup, prop_3_4_1_limsup P hA⟩

/-! ## Borel-Cantelli Lemma -/

/-- **Borel-Cantelli I.** -/
theorem borel_cantelli_one (P : Measure Ω) {A : ℕ → Set Ω} (hsum : ∑' n, P (A n) ≠ ∞) :
    P (limsup A atTop) = 0 :=
  measure_limsup_atTop_eq_zero hsum

/-- The elementary bound `∏ᵢ(1-pᵢ) ≤ exp(-∑ᵢpᵢ)`, from `1 - p ≤ exp(-p)` termwise
(`Real.add_one_le_exp`), used in the slide's proof of Borel-Cantelli II. -/
theorem prod_one_sub_le_exp_neg_sum (s : Finset ℕ) (p : ℕ → ℝ) (hp1 : ∀ i, p i ≤ 1) :
    ∏ i ∈ s, (1 - p i) ≤ Real.exp (-(∑ i ∈ s, p i)) := by
  have h1 : ∏ i ∈ s, (1 - p i) ≤ ∏ i ∈ s, Real.exp (-(p i)) :=
    Finset.prod_le_prod₀ (fun i _ => by linarith [hp1 i])
      (fun i _ => by linarith [Real.add_one_le_exp (-(p i))])
  have h2 : ∏ i ∈ s, Real.exp (-(p i)) = Real.exp (-(∑ i ∈ s, p i)) := by
    rw [← Real.exp_sum]
    congr 1
    rw [Finset.sum_neg_distrib]
  rwa [h2] at h1

/-- Shifting an `ℝ≥0∞`-sum by `n` preserves divergence to `∞`, for a sequence of terms each
`≠ ∞` (here, each `≤ 1`). Proved by `n` applications of Mathlib's single-step shift fact
`ENNReal.tsum_add_one_eq_top`. -/
theorem tsum_shift_eq_top {f : ℕ → ℝ≥0∞} (hf : ∀ i, f i ≠ ∞) (hsum : ∑' i, f i = ∞) :
    ∀ n, ∑' i, f (i + n) = ∞ := by
  intro n
  induction n with
  | zero => simpa using hsum
  | succ k ih =>
    have hg0 : f (0 + k) ≠ ∞ := by simpa using hf k
    have hres := ENNReal.tsum_add_one_eq_top (f := fun i => f (i + k)) ih hg0
    have heq : (fun m : ℕ => f (m + 1 + k)) = fun m => f (m + (k + 1)) := by
      funext m; congr 1; omega
    rwa [heq] at hres

/-- **Borel-Cantelli II.** -/
theorem borel_cantelli_two (P : Measure Ω) [IsProbabilityMeasure P] {A : ℕ → Set Ω}
    (hAmeas : ∀ n, MeasurableSet (A n)) (hindep : IndepEvents P A)
    (hsum : ∑' n, P (A n) = ∞) :
    P (limsup A atTop) = 1 := by
  have hfin : ∀ n, P (A n) ≠ ∞ := fun n => measure_ne_top P _
  have hp1 : ∀ n, (P (A n)).toReal ≤ 1 := by
    intro n
    have h : P (A n) ≤ 1 := prob_le_one
    exact (ENNReal.toReal_le_toReal (hfin n) ENNReal.one_ne_top).mpr h |>.trans_eq
      ENNReal.toReal_one
  -- Step: for each `n`, `P (⋂ k ≥ n, A k ᶜ) = 0`.
  have hnull : ∀ n, P (⋂ i ≥ n, (A i)ᶜ) = 0 := by
    intro n
    have htail : ∑' i, P (A (i + n)) = ∞ := tsum_shift_eq_top hfin hsum n
    -- the partial `ℝ≥0∞`-sums from `n` onward tend to `⊤`
    have hge_top : Tendsto (fun N => ∑ i ∈ Finset.range N, P (A (i + n))) atTop (𝓝 ⊤) := by
      rw [show (⊤ : ℝ≥0∞) = ⨆ N, ∑ i ∈ Finset.range N, P (A (i + n)) by
        rw [← ENNReal.tsum_eq_iSup_nat]; exact htail.symm]
      exact tendsto_atTop_iSup fun N M hNM =>
        Finset.sum_le_sum_of_subset (Finset.range_subset_range.mpr hNM)
    have hge_top' : ∀ c : ℝ≥0∞, c < ⊤ →
        ∀ᶠ N in atTop, c < ∑ i ∈ Finset.range N, P (A (i + n)) :=
      nhds_top_basis.tendsto_right_iff.mp hge_top
    -- hence the corresponding real partial sums (of `.toReal`) tend to `atTop`
    have hreal_atTop :
        Tendsto (fun N => ∑ i ∈ Finset.range N, (P (A (i + n))).toReal) atTop atTop := by
      rw [tendsto_atTop]
      intro M
      filter_upwards [hge_top' (ENNReal.ofReal (max M 0)) ENNReal.ofReal_lt_top] with N hN
      have hfinN : ∑ i ∈ Finset.range N, P (A (i + n)) ≠ ∞ :=
        (ENNReal.sum_lt_top.mpr fun i _ => (hfin (i + n)).lt_top).ne
      have hle := (ENNReal.toReal_lt_toReal ENNReal.ofReal_ne_top hfinN).mpr hN
      rw [ENNReal.toReal_ofReal (le_max_right M 0), ENNReal.toReal_sum fun i _ => hfin (i + n)]
        at hle
      linarith [le_max_left M 0]
    -- so the elementary bound's right-hand side tends to `0`
    have hbound_tendsto :
        Tendsto (fun N => Real.exp (-(∑ i ∈ Finset.range N, (P (A (i + n))).toReal)))
          atTop (𝓝 0) := by
      have h1 : Tendsto (fun N => -(∑ i ∈ Finset.range N, (P (A (i + n))).toReal)) atTop atBot :=
        tendsto_neg_atTop_atBot.comp hreal_atTop
      exact Real.tendsto_exp_atBot.comp h1
    have hbound_tendsto' :
        Tendsto
          (fun N => ENNReal.ofReal
            (Real.exp (-(∑ i ∈ Finset.range N, (P (A (i + n))).toReal)))) atTop (𝓝 0) :=
      (ENNReal.continuous_ofReal.tendsto (0 : ℝ)).comp hbound_tendsto
    have hbound : ∀ N : ℕ,
        P (⋂ i ≥ n, (A i)ᶜ) ≤
          ENNReal.ofReal (Real.exp (-(∑ i ∈ Finset.range N, (P (A (i + n))).toReal))) := by
      intro N
      have hsub : (⋂ i ≥ n, (A i)ᶜ) ⊆ ⋂ i ∈ Finset.Ico n (n + N), (A i)ᶜ := by
        intro x hx
        simp only [mem_iInter] at hx ⊢
        intro i hi
        exact hx i (Finset.mem_Ico.mp hi).1
      have h1 : P (⋂ i ≥ n, (A i)ᶜ) ≤ P (⋂ i ∈ Finset.Ico n (n + N), (A i)ᶜ) :=
        measure_mono hsub
      have h2 := IndepEvents.prod_compl hAmeas hindep (Finset.Ico n (n + N))
      have h3 : ∏ i ∈ Finset.Ico n (n + N), (1 - P (A i)) =
          ∏ i ∈ Finset.range N, (1 - P (A (i + n))) := by
        rw [Finset.prod_Ico_eq_prod_range, Nat.add_sub_cancel_left]
        exact Finset.prod_congr rfl fun i _ => by rw [add_comm n i]
      have h4 : (∏ i ∈ Finset.range N, (1 - P (A (i + n)))).toReal =
          ∏ i ∈ Finset.range N, (1 - (P (A (i + n))).toReal) := by
        rw [ENNReal.toReal_prod]
        exact Finset.prod_congr rfl fun i _ =>
          ENNReal.toReal_sub_of_le prob_le_one ENNReal.one_ne_top
      have h5 : ∏ i ∈ Finset.range N, (1 - (P (A (i + n))).toReal) ≤
          Real.exp (-(∑ i ∈ Finset.range N, (P (A (i + n))).toReal)) :=
        prod_one_sub_le_exp_neg_sum _ _ (fun i => hp1 (i + n))
      have hne : ∏ i ∈ Finset.range N, (1 - P (A (i + n))) ≠ ∞ :=
        ENNReal.prod_ne_top fun i _ => ne_top_of_le_ne_top ENNReal.one_ne_top tsub_le_self
      calc P (⋂ i ≥ n, (A i)ᶜ)
          ≤ P (⋂ i ∈ Finset.Ico n (n + N), (A i)ᶜ) := h1
        _ = ∏ i ∈ Finset.Ico n (n + N), (1 - P (A i)) := h2
        _ = ∏ i ∈ Finset.range N, (1 - P (A (i + n))) := h3
        _ = ENNReal.ofReal ((∏ i ∈ Finset.range N, (1 - P (A (i + n)))).toReal) :=
            (ENNReal.ofReal_toReal hne).symm
        _ = ENNReal.ofReal (∏ i ∈ Finset.range N, (1 - (P (A (i + n))).toReal)) := by rw [h4]
        _ ≤ ENNReal.ofReal (Real.exp (-(∑ i ∈ Finset.range N, (P (A (i + n))).toReal))) :=
            ENNReal.ofReal_le_ofReal h5
    exact le_antisymm (ge_of_tendsto' hbound_tendsto' hbound) zero_le
  -- Assemble: `P(limsupᶜ) ≤ ∑' P(⋂ᵢ≥ₙ Aᵢᶜ) = 0`, so `P(limsup) = 1`.
  have hAlimmeas : MeasurableSet (limsup A atTop) := by
    rw [limsup_eq_iInter_iUnion]
    exact MeasurableSet.iInter fun n =>
      MeasurableSet.iUnion fun i => MeasurableSet.iUnion fun _ => hAmeas i
  have hcompl : P (limsup A atTop)ᶜ = 0 := by
    rw [compl_limsup, liminf_eq_iUnion_iInter]
    have hle : P (⋃ n, ⋂ i ≥ n, (compl ∘ A) i) ≤ ∑' n, P (⋂ i ≥ n, (compl ∘ A) i) :=
      measure_iUnion_le _
    have hzero : ∑' n, P (⋂ i ≥ n, (compl ∘ A) i) = 0 :=
      tsum_eq_zero_iff.mpr fun n => hnull n
    exact le_antisymm (hzero ▸ hle) zero_le
  have heq : P (limsup A atTop)ᶜ = 1 - P (limsup A atTop) := prob_compl_eq_one_sub hAlimmeas
  rw [hcompl] at heq
  have hle1 : (1 : ℝ≥0∞) ≤ P (limsup A atTop) := tsub_eq_zero_iff_le.mp heq.symm
  exact le_antisymm prob_le_one hle1
