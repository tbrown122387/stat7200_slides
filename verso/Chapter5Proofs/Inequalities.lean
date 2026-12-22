import Chapter4Proofs
import Mathlib.Analysis.Convex.Deriv

open MeasureTheory Set Filter
open scoped ENNReal Topology Classical

variable {Ω : Type*} [MeasurableSpace Ω]

/-! ## Variance (needed for "Chebyshev's Inequality") -/

/-- `Var(Y) = E[(Y-μ_Y)^2]` (slide "Markov's Inequality", Chebyshev corollary). -/
noncomputable def Variance (X : Ω → ℝ) (P : Measure Ω) : ℝ :=
  Exp (fun ω => (X ω - Exp X P) ^ 2) P

/-! ## Reusable building blocks

None of these are their own book slide; they package pointwise-nonnegativity-to-`Exp`
arguments that `markov_inequality`, `cauchy_schwarz_inequality`, `exp_mono`, and
`jensens_inequality` all need. -/

/-- A nonnegative RV's negative part vanishes identically, so its `Exp` is just the `toReal` of
its `NNExp`. -/
theorem exp_eq_nnExp_toReal {X : Ω → ℝ} (hXnn : ∀ ω, 0 ≤ X ω) (P : Measure Ω)
    [IsProbabilityMeasure P] : Exp X P = (NNExp X hXnn P).toReal := by
  unfold Exp
  have hXppos : ∀ ω, 0 ≤ X⁺ ω := fun ω => posPart_nonneg (X ω)
  have hXnpos : ∀ ω, 0 ≤ X⁻ ω := fun ω => negPart_nonneg (X ω)
  have hXp : X⁺ = X := funext fun ω => by rw [posPart_apply]; exact max_eq_left (hXnn ω)
  have hXn : X⁻ = fun _ : Ω => (0 : ℝ) :=
    funext fun ω => by rw [negPart_apply]; exact max_eq_right (by linarith [hXnn ω])
  rw [nnExp_congr hXppos hXnn hXp P, nnExp_congr hXnpos (fun _ => le_refl 0) hXn P, nnExp_zero P]
  simp

/-- `Exp` of a pointwise-nonnegative function is nonnegative. -/
theorem exp_nonneg_of_nonneg {X : Ω → ℝ} (hXnn : ∀ ω, 0 ≤ X ω) (P : Measure Ω)
    [IsProbabilityMeasure P] : 0 ≤ Exp X P := by
  rw [exp_eq_nnExp_toReal hXnn P]; exact ENNReal.toReal_nonneg

/-- A nonnegative RV dominated pointwise by a nonnegative finite-expectation RV itself has
finite expectation. -/
theorem hasFiniteExp_of_nonneg_le {X Y : Ω → ℝ} (hXnn : ∀ ω, 0 ≤ X ω) (hYnn : ∀ ω, 0 ≤ Y ω)
    (hle : ∀ ω, X ω ≤ Y ω) (P : Measure Ω) [IsProbabilityMeasure P] (hYfin : HasFiniteExp Y P) :
    HasFiniteExp X P := by
  have hXppos : ∀ ω, 0 ≤ X⁺ ω := fun ω => posPart_nonneg (X ω)
  have hXnpos : ∀ ω, 0 ≤ X⁻ ω := fun ω => negPart_nonneg (X ω)
  have hYppos : ∀ ω, 0 ≤ Y⁺ ω := fun ω => posPart_nonneg (Y ω)
  have hXp : X⁺ = X := funext fun ω => by rw [posPart_apply]; exact max_eq_left (hXnn ω)
  have hXn : X⁻ = fun _ : Ω => (0 : ℝ) := funext fun ω => by
    rw [negPart_apply]; exact max_eq_right (by linarith [hXnn ω])
  have hYp : Y⁺ = Y := funext fun ω => by rw [posPart_apply]; exact max_eq_left (hYnn ω)
  have hYfinY : NNExp Y hYnn P ≠ ∞ := by
    rw [← nnExp_congr hYppos hYnn hYp P]
    exact hYfin.1
  have hXfinX : NNExp X hXnn P ≠ ∞ := ne_top_of_le_ne_top hYfinY (nnExp_mono hXnn hYnn hle P)
  refine ⟨?_, ?_⟩
  · rw [nnExp_congr hXppos hXnn hXp P]; exact hXfinX
  · rw [nnExp_congr hXnpos (fun _ => le_refl 0) hXn P, nnExp_zero P]
    exact ENNReal.zero_ne_top

/-- Constant functions have finite expectation, via the same `IsSimpleRV`/`nnExp_of_simple`
machinery `Chapter4Proofs.lean`'s `nnExp_zero` uses. -/
theorem hasFiniteExp_const (a : ℝ) (P : Measure Ω) [IsProbabilityMeasure P] :
    HasFiniteExp (fun _ : Ω => a) P := by
  have hppos : ∀ ω : Ω, 0 ≤ (fun _ : Ω => a)⁺ ω := fun ω => posPart_nonneg a
  have hnpos : ∀ ω : Ω, 0 ≤ (fun _ : Ω => a)⁻ ω := fun ω => negPart_nonneg a
  have hp : (fun _ : Ω => a)⁺ = fun _ : Ω => max a 0 := funext fun ω => posPart_apply _ ω
  have hn : (fun _ : Ω => a)⁻ = fun _ : Ω => max (-a) 0 := funext fun ω => negPart_apply _ ω
  have hSp : IsSimpleRV (fun _ : Ω => max a 0) :=
    ⟨measurable_const, (Set.finite_singleton (max a 0)).subset (by rintro _ ⟨ω, rfl⟩; rfl)⟩
  have hSn : IsSimpleRV (fun _ : Ω => max (-a) 0) :=
    ⟨measurable_const, (Set.finite_singleton (max (-a) 0)).subset (by rintro _ ⟨ω, rfl⟩; rfl)⟩
  refine ⟨?_, ?_⟩
  · rw [nnExp_congr hppos (fun _ => le_max_right a 0) hp P,
      nnExp_of_simple hSp (fun _ => le_max_right a 0) P]
    exact ENNReal.ofReal_ne_top
  · rw [nnExp_congr hnpos (fun _ => le_max_right (-a) 0) hn P,
      nnExp_of_simple hSn (fun _ => le_max_right (-a) 0) P]
    exact ENNReal.ofReal_ne_top

/-- `Exp` of a constant function is that constant. -/
theorem exp_const (a : ℝ) (P : Measure Ω) [IsProbabilityMeasure P] :
    Exp (fun _ : Ω => a) P = a := by
  unfold Exp
  have hppos : ∀ ω : Ω, 0 ≤ (fun _ : Ω => a)⁺ ω := fun ω => posPart_nonneg a
  have hnpos : ∀ ω : Ω, 0 ≤ (fun _ : Ω => a)⁻ ω := fun ω => negPart_nonneg a
  have hp : (fun _ : Ω => a)⁺ = fun _ : Ω => max a 0 := funext fun ω => posPart_apply _ ω
  have hn : (fun _ : Ω => a)⁻ = fun _ : Ω => max (-a) 0 := funext fun ω => negPart_apply _ ω
  have hSp : IsSimpleRV (fun _ : Ω => max a 0) :=
    ⟨measurable_const, (Set.finite_singleton (max a 0)).subset (by rintro _ ⟨ω, rfl⟩; rfl)⟩
  have hSn : IsSimpleRV (fun _ : Ω => max (-a) 0) :=
    ⟨measurable_const, (Set.finite_singleton (max (-a) 0)).subset (by rintro _ ⟨ω, rfl⟩; rfl)⟩
  rw [nnExp_congr hppos (fun _ => le_max_right a 0) hp P,
    nnExp_congr hnpos (fun _ => le_max_right (-a) 0) hn P,
    nnExp_of_simple hSp (fun _ => le_max_right a 0) P,
    nnExp_of_simple hSn (fun _ => le_max_right (-a) 0) P]
  haveI := nonempty_of_isProbabilityMeasure P
  have hSPexp : SimpleExp (fun _ : Ω => max a 0) hSp P = max a 0 := by
    unfold SimpleExp
    have hTF : hSp.2.toFinset = {max a 0} := by
      ext x; rw [Set.Finite.mem_toFinset, Set.range_const]; simp
    rw [hTF]; simp [measure_univ]
  have hSNexp : SimpleExp (fun _ : Ω => max (-a) 0) hSn P = max (-a) 0 := by
    unfold SimpleExp
    have hTF : hSn.2.toFinset = {max (-a) 0} := by
      ext x; rw [Set.Finite.mem_toFinset, Set.range_const]; simp
    rw [hTF]; simp [measure_univ]
  rw [hSPexp, hSNexp, ENNReal.toReal_ofReal (le_max_right a 0),
    ENNReal.toReal_ofReal (le_max_right (-a) 0)]
  rcases le_total 0 a with ha | ha
  · rw [max_eq_left ha, max_eq_right (by linarith : -a ≤ 0)]; ring
  · rw [max_eq_right ha, max_eq_left (by linarith : 0 ≤ -a)]; ring

/-! ## Order Preservation for General RVs

**Formalization note:** the book's Exercise 4.3.2 ("Order preserving... continue to hold for
arbitrary RVs with well-defined expectation") was left as a cited-without-proof exercise in
`Chapter4Proofs.lean`. Jensen's inequality below needs it directly, so we prove it here. -/
theorem exp_mono {X Y : Ω → ℝ} (hXm : Measurable X) (hYm : Measurable Y) (P : Measure Ω)
    [IsProbabilityMeasure P] (hXfin : HasFiniteExp X P) (hYfin : HasFiniteExp Y P)
    (hle : ∀ ω, X ω ≤ Y ω) : Exp X P ≤ Exp Y P := by
  have hNXfin : HasFiniteExp (fun ω => (-1 : ℝ) * X ω) P := hXfin.const_mul hXm P (-1)
  have hNXm : Measurable (fun ω => (-1 : ℝ) * X ω) := hXm.const_mul (-1)
  have hDnn : ∀ ω, 0 ≤ Y ω + (-1 : ℝ) * X ω := fun ω => by linarith [hle ω]
  have hDnonneg : 0 ≤ Exp (fun ω => Y ω + (-1 : ℝ) * X ω) P := exp_nonneg_of_nonneg hDnn P
  rw [exp_add hYm hNXm P hYfin hNXfin, exp_const_mul hXm P hXfin (-1)] at hDnonneg
  linarith

/-! ## Markov's Inequality -/

/-- **Markov's Inequality** (slide): for nonnegative `X` with finite expectation and `α > 0`,
`P(X ≥ α) ≤ E(X)/α`. -/
theorem markov_inequality {X : Ω → ℝ} (hXm : Measurable X) (hXnn : ∀ ω, 0 ≤ X ω)
    (P : Measure Ω) [IsProbabilityMeasure P] (hXfin : HasFiniteExp X P) {α : ℝ} (hα : 0 < α) :
    (P {ω | α ≤ X ω}).toReal ≤ Exp X P / α := by
  classical
  set A : Set Ω := {ω | α ≤ X ω} with hAdef
  have hAmeas : MeasurableSet A := hXm measurableSet_Ici
  set g : Ω → ℝ := fun ω => if ω ∈ A then α else 0 with hgdef
  have hgeval : ∀ ω, g ω = if ω ∈ A then α else 0 := fun ω => rfl
  have hgnn : ∀ ω, 0 ≤ g ω := by
    intro ω; rw [hgeval]; split
    · exact hα.le
    · exact le_refl 0
  have hgle : ∀ ω, g ω ≤ X ω := by
    intro ω; rw [hgeval]; split
    · next h => exact h
    · next => exact hXnn ω
  have hgfin : (Set.range g).Finite := by
    apply Set.Finite.subset ((Set.finite_singleton α).insert (0 : ℝ))
    rintro _ ⟨ω, rfl⟩
    rw [hgeval]; split
    · exact Set.mem_insert_of_mem _ rfl
    · exact Set.mem_insert _ _
  have hgm : Measurable g := Measurable.ite hAmeas measurable_const measurable_const
  have hgS : IsSimpleRV g := ⟨hgm, hgfin⟩
  have hgSexp : SimpleExp g hgS P = α * (P A).toReal := by
    have heq := simpleExp_eq_sum' hgS P (Finset.univ : Finset Bool)
      (fun b => if b then A else Aᶜ) (fun b => if b then α else 0)
      (fun b _ => by
        rcases b with _ | _ <;> first | exact hAmeas.compl | exact hAmeas)
      (fun b _ c _ hbc => by
        rcases b with _ | _ <;> rcases c with _ | _ <;>
          first
            | exact absurd rfl hbc
            | exact disjoint_compl_left
            | exact disjoint_compl_right)
      (by
        ext ω
        simp only [mem_iUnion, Finset.mem_univ, exists_true_left, mem_univ, iff_true]
        by_cases h : ω ∈ A
        · exact ⟨true, by simp [h]⟩
        · exact ⟨false, by simp [h]⟩)
      (fun b _ ω hω => by
        rcases b with _ | _ <;> rw [hgeval] <;> simp_all)
    rw [heq, Fintype.sum_bool]
    simp
  have hgXnn : NNExp g hgnn P ≤ NNExp X hXnn P := nnExp_mono hgnn hXnn hgle P
  rw [nnExp_of_simple hgS hgnn P, hgSexp] at hgXnn
  have hXppos : ∀ ω, 0 ≤ X⁺ ω := fun ω => posPart_nonneg (X ω)
  have hXp : X⁺ = X := funext fun ω => by rw [posPart_apply]; exact max_eq_left (hXnn ω)
  have hXfinNN : NNExp X hXnn P ≠ ∞ := by
    rw [← nnExp_congr hXppos hXnn hXp P]
    exact hXfin.1
  have hreal : α * (P A).toReal ≤ (NNExp X hXnn P).toReal :=
    (ENNReal.ofReal_le_iff_le_toReal hXfinNN).mp hgXnn
  rw [← exp_eq_nnExp_toReal hXnn P] at hreal
  rw [le_div_iff₀ hα, mul_comm]
  exact hreal

/-! ## Chebyshev's Inequality -/

/-- **Chebyshev's Inequality** (slide), applying `markov_inequality` to `(Y-μ_Y)²`. -/
theorem chebyshev_inequality {Y : Ω → ℝ} (hYm : Measurable Y) (P : Measure Ω)
    [IsProbabilityMeasure P] (hYfin : HasFiniteExp (fun ω => (Y ω - Exp Y P) ^ 2) P)
    {α : ℝ} (hα : 0 < α) :
    (P {ω | α ≤ |Y ω - Exp Y P|}).toReal ≤ Variance Y P / α ^ 2 := by
  set Z : Ω → ℝ := fun ω => (Y ω - Exp Y P) ^ 2 with hZdef
  have hZm : Measurable Z := (hYm.sub_const (Exp Y P)).pow_const 2
  have hZnn : ∀ ω, 0 ≤ Z ω := fun ω => sq_nonneg _
  have hmarkov := markov_inequality hZm hZnn P hYfin (α := α ^ 2) (by positivity)
  have hsetEq : {ω | α ^ 2 ≤ Z ω} = {ω | α ≤ |Y ω - Exp Y P|} := by
    ext ω
    simp only [hZdef, mem_setOf_eq]
    rw [sq_le_sq, abs_of_pos hα]
  rwa [hsetEq] at hmarkov

/-! ## The Cauchy-Schwarz Inequality -/

/-- **The Cauchy-Schwarz Inequality** (slide): for `X, Y` with `E(X²), E(Y²) < ∞` (and, to
avoid the degenerate a.e.-zero case of dividing by `√0`, both strictly positive — a minor
strengthening of the book's hypotheses, in the same spirit as `Chapter4Proofs.lean`'s own
restriction of `HasFiniteExp` to "both parts finite" rather than "at least one"),
`E(|XY|) ≤ √(E(X²)E(Y²))`. -/
theorem cauchy_schwarz_inequality {X Y : Ω → ℝ} (hXm : Measurable X) (hYm : Measurable Y)
    (P : Measure Ω) [IsProbabilityMeasure P]
    (hXsqfin : HasFiniteExp (fun ω => (X ω) ^ 2) P) (hYsqfin : HasFiniteExp (fun ω => (Y ω) ^ 2) P)
    (hXpos : 0 < Exp (fun ω => (X ω) ^ 2) P) (hYpos : 0 < Exp (fun ω => (Y ω) ^ 2) P) :
    Exp (fun ω => |X ω * Y ω|) P
      ≤ Real.sqrt (Exp (fun ω => (X ω) ^ 2) P * Exp (fun ω => (Y ω) ^ 2) P) := by
  set ex2 := Exp (fun ω => (X ω) ^ 2) P with hex2
  set ey2 := Exp (fun ω => (Y ω) ^ 2) P with hey2
  set sx := Real.sqrt ex2 with hsx
  set sy := Real.sqrt ey2 with hsy
  have hsxpos : 0 < sx := Real.sqrt_pos.mpr hXpos
  have hsypos : 0 < sy := Real.sqrt_pos.mpr hYpos
  have hsx2 : sx ^ 2 = ex2 := Real.sq_sqrt hXpos.le
  have hsy2 : sy ^ 2 = ey2 := Real.sq_sqrt hYpos.le
  -- `|XY|` has finite expectation, via the pointwise AM-GM bound `|XY| ≤ (X²+Y²)/2`
  have hXYm : Measurable (fun ω => X ω * Y ω) := hXm.mul hYm
  have hXYabsm : Measurable (fun ω => |X ω * Y ω|) := hXYm.abs
  have hAMGM : ∀ ω, |X ω * Y ω| ≤ ((X ω) ^ 2 + (Y ω) ^ 2) / 2 := by
    intro ω
    rw [abs_le]
    constructor
    · nlinarith [sq_nonneg (X ω + Y ω)]
    · nlinarith [sq_nonneg (X ω - Y ω)]
  set S : Ω → ℝ := fun ω => (X ω) ^ 2 + (Y ω) ^ 2 with hSdef
  have hSm : Measurable S := (hXm.pow_const 2).add (hYm.pow_const 2)
  have hSfin : HasFiniteExp S P := hXsqfin.add (hXm.pow_const 2) (hYm.pow_const 2) P hYsqfin
  set Shalf : Ω → ℝ := fun ω => S ω / 2 with hShalfdef
  have hShalffin : HasFiniteExp Shalf P := by
    have h : HasFiniteExp (fun ω => (1 / 2 : ℝ) * S ω) P := hSfin.const_mul hSm P (1 / 2 : ℝ)
    have heq : (fun ω => (1 / 2 : ℝ) * S ω) = Shalf := by funext ω; rw [hShalfdef]; ring
    rwa [heq] at h
  have hAMGM' : ∀ ω, |X ω * Y ω| ≤ Shalf ω := by intro ω; rw [hShalfdef, hSdef]; exact hAMGM ω
  have hXYabsfin : HasFiniteExp (fun ω => |X ω * Y ω|) P :=
    hasFiniteExp_of_nonneg_le (fun ω => abs_nonneg _) (fun ω => by rw [hShalfdef, hSdef]; positivity)
      hAMGM' P hShalffin
  -- the book's displayed computation: `U := |X|/sx`, `V := |Y|/sy`, expand `0 ≤ E[(U-V)²]`
  set U : Ω → ℝ := fun ω => |X ω| / sx with hUdef
  set V : Ω → ℝ := fun ω => |Y ω| / sy with hVdef
  have hUm : Measurable U := hXm.abs.div_const sx
  have hVm : Measurable V := hYm.abs.div_const sy
  have hUsq : ∀ ω, U ω ^ 2 = (sx ^ 2)⁻¹ * (X ω) ^ 2 := fun ω => by
    rw [hUdef, div_pow, sq_abs]; ring
  have hVsq : ∀ ω, V ω ^ 2 = (sy ^ 2)⁻¹ * (Y ω) ^ 2 := fun ω => by
    rw [hVdef, div_pow, sq_abs]; ring
  have hUV : ∀ ω, U ω * V ω = (sx * sy)⁻¹ * |X ω * Y ω| := fun ω => by
    rw [hUdef, hVdef, abs_mul]; field_simp
  have hUsqfin : HasFiniteExp (fun ω => U ω ^ 2) P := by
    rw [show (fun ω => U ω ^ 2) = fun ω => (sx ^ 2)⁻¹ * (X ω) ^ 2 from funext hUsq]
    exact hXsqfin.const_mul (hXm.pow_const 2) P (sx ^ 2)⁻¹
  have hVsqfin : HasFiniteExp (fun ω => V ω ^ 2) P := by
    rw [show (fun ω => V ω ^ 2) = fun ω => (sy ^ 2)⁻¹ * (Y ω) ^ 2 from funext hVsq]
    exact hYsqfin.const_mul (hYm.pow_const 2) P (sy ^ 2)⁻¹
  have hUVfin : HasFiniteExp (fun ω => U ω * V ω) P := by
    rw [show (fun ω => U ω * V ω) = fun ω => (sx * sy)⁻¹ * |X ω * Y ω| from funext hUV]
    exact hXYabsfin.const_mul hXYabsm P (sx * sy)⁻¹
  have hUsqexp : Exp (fun ω => U ω ^ 2) P = 1 := by
    rw [show (fun ω => U ω ^ 2) = fun ω => (sx ^ 2)⁻¹ * (X ω) ^ 2 from funext hUsq,
      exp_const_mul (hXm.pow_const 2) P hXsqfin (sx ^ 2)⁻¹, hsx2]
    exact inv_mul_cancel₀ hXpos.ne'
  have hVsqexp : Exp (fun ω => V ω ^ 2) P = 1 := by
    rw [show (fun ω => V ω ^ 2) = fun ω => (sy ^ 2)⁻¹ * (Y ω) ^ 2 from funext hVsq,
      exp_const_mul (hYm.pow_const 2) P hYsqfin (sy ^ 2)⁻¹, hsy2]
    exact inv_mul_cancel₀ hYpos.ne'
  have hUVexp : Exp (fun ω => U ω * V ω) P = (sx * sy)⁻¹ * Exp (fun ω => |X ω * Y ω|) P := by
    rw [show (fun ω => U ω * V ω) = fun ω => (sx * sy)⁻¹ * |X ω * Y ω| from funext hUV,
      exp_const_mul hXYabsm P hXYabsfin (sx * sy)⁻¹]
  -- `D := U² - 2(U·V) + V² = (U - V)²`, so `0 ≤ E(D) = E(U²) - 2E(UV) + E(V²) = 2 - 2E|XY|/(sx·sy)`
  have hUVm : Measurable (fun ω => U ω * V ω) := hUm.mul hVm
  set NUV : Ω → ℝ := fun ω => (-2 : ℝ) * (U ω * V ω) with hNUVdef
  have hNUVm : Measurable NUV := hUVm.const_mul (-2)
  have hNUVfin : HasFiniteExp NUV P := hUVfin.const_mul hUVm P (-2)
  have hNUVexp : Exp NUV P = (-2 : ℝ) * Exp (fun ω => U ω * V ω) P :=
    exp_const_mul hUVm P hUVfin (-2)
  set A1 : Ω → ℝ := fun ω => U ω ^ 2 + NUV ω with hA1def
  have hUsqm : Measurable (fun ω => U ω ^ 2) := hUm.pow_const 2
  have hVsqm : Measurable (fun ω => V ω ^ 2) := hVm.pow_const 2
  have hA1m : Measurable A1 := hUsqm.add hNUVm
  have hA1fin : HasFiniteExp A1 P := hUsqfin.add hUsqm hNUVm P hNUVfin
  have hA1exp : Exp A1 P = Exp (fun ω => U ω ^ 2) P + Exp NUV P :=
    exp_add hUsqm hNUVm P hUsqfin hNUVfin
  set D : Ω → ℝ := fun ω => A1 ω + V ω ^ 2 with hDdef
  have hDfin : HasFiniteExp D P := hA1fin.add hA1m hVsqm P hVsqfin
  have hDexp : Exp D P = Exp A1 P + Exp (fun ω => V ω ^ 2) P := exp_add hA1m hVsqm P hA1fin hVsqfin
  have hDnonneg : 0 ≤ Exp D P := by
    have heq : D = fun ω => (U ω - V ω) ^ 2 := by
      funext ω; rw [hDdef, hA1def, hNUVdef]; ring
    rw [heq]
    exact exp_nonneg_of_nonneg (fun ω => sq_nonneg _) P
  rw [hDexp, hA1exp, hNUVexp, hUsqexp, hVsqexp, hUVexp] at hDnonneg
  -- `hDnonneg : 0 ≤ (1 + (-2) * ((sx*sy)⁻¹ * E|XY|)) + 1`
  have hprod_pos : 0 < sx * sy := mul_pos hsxpos hsypos
  have hinv : (sx * sy) * (sx * sy)⁻¹ = 1 := mul_inv_cancel₀ hprod_pos.ne'
  have hstep : (sx * sy)⁻¹ * Exp (fun ω => |X ω * Y ω|) P ≤ 1 := by linarith [hDnonneg]
  have hfinal : Exp (fun ω => |X ω * Y ω|) P ≤ sx * sy := by
    have hmul := mul_le_mul_of_nonneg_left hstep hprod_pos.le
    rwa [← mul_assoc, hinv, one_mul, mul_one] at hmul
  calc Exp (fun ω => |X ω * Y ω|) P ≤ sx * sy := hfinal
    _ = Real.sqrt (ex2 * ey2) := by rw [hsx, hsy, ← Real.sqrt_mul hXpos.le]

/-! ## Jensen's Inequality -/

/-- **Jensen's Inequality** (slide), via the book's own "supporting tangent line" argument:
find an affine `g(y) = φ(x₀) + c(y-x₀)` (`x₀ := E(X)`, `c` the right derivative of `φ` at `x₀`)
with `g ≤ φ` everywhere and `g(x₀) = φ(x₀)`, then `E(φ(X)) ≥ E(g(X)) = g(E(X)) = φ(E(X))`.

**Formalization note:** the existence of this supporting line — `g ≤ φ` on all of `ℝ` — is the
one place in this file that cites Mathlib building blocks rather than proving everything from
the chapter's own machinery: `ConvexOn.rightDeriv_le_slope_of_mem_interior`,
`ConvexOn.slope_le_leftDeriv_of_mem_interior`, and `ConvexOn.leftDeriv_le_rightDeriv_of_mem_interior`
from `Mathlib.Analysis.Convex.Deriv` give exactly the raw one-sided-derivative/slope comparisons
the book's own geometric argument is based on. This is unlike Mathlib's own packaged
`ConvexOn.map_integral_le`, which goes through convex-epigraph/average-membership machinery
instead of this explicit tangent-line construction — so it's not usable as a drop-in substitute
for the book's argument the way it would need to be to skip this derivation. -/
theorem jensens_inequality {X : Ω → ℝ} (hXm : Measurable X) (P : Measure Ω)
    [IsProbabilityMeasure P] (hXfin : HasFiniteExp X P) {φ : ℝ → ℝ}
    (hφ : ConvexOn ℝ Set.univ φ) (hφm : Measurable φ) (hφXfin : HasFiniteExp (φ ∘ X) P) :
    φ (Exp X P) ≤ Exp (φ ∘ X) P := by
  set x0 := Exp X P with hx0def
  set c := derivWithin φ (Set.Ioi x0) x0 with hcdef
  have hx0interior : x0 ∈ interior (Set.univ : Set ℝ) := by rw [interior_univ]; exact mem_univ _
  set g : ℝ → ℝ := fun y => φ x0 + c * (y - x0) with hgdef
  have hgle : ∀ y, g y ≤ φ y := by
    intro y
    rcases lt_trichotomy y x0 with h | h | h
    · have hslope := hφ.slope_le_leftDeriv_of_mem_interior (mem_univ y) hx0interior h
      have hleftright := hφ.leftDeriv_le_rightDeriv_of_mem_interior hx0interior
      have hslope2 : slope φ y x0 ≤ c := hslope.trans hleftright
      rw [slope_def_field] at hslope2
      have hx0y : (0 : ℝ) < x0 - y := by linarith
      rw [div_le_iff₀ hx0y] at hslope2
      rw [hgdef]
      nlinarith [hslope2]
    · rw [hgdef, h]; simp
    · have hslope := hφ.rightDeriv_le_slope_of_mem_interior hx0interior (mem_univ y) h
      rw [slope_def_field] at hslope
      have hyx0 : (0 : ℝ) < y - x0 := by linarith
      rw [le_div_iff₀ hyx0] at hslope
      rw [hgdef]
      nlinarith [hslope]
  have heqgX : g ∘ X = fun ω => (φ x0 - c * x0) + c * X ω := by
    funext ω; simp only [Function.comp_apply, hgdef]; ring
  have hgXm : Measurable (g ∘ X) := by
    rw [heqgX]; exact measurable_const.add (hXm.const_mul c)
  have hgXfin : HasFiniteExp (g ∘ X) P := by
    rw [heqgX]
    exact (hasFiniteExp_const (φ x0 - c * x0) P).add measurable_const (hXm.const_mul c) P
      (hXfin.const_mul hXm P c)
  have hgXle : ∀ ω, (g ∘ X) ω ≤ (φ ∘ X) ω := fun ω => hgle (X ω)
  have hmono := exp_mono hgXm (hφm.comp hXm) P hgXfin hφXfin hgXle
  have hgXexp : Exp (g ∘ X) P = φ x0 := by
    rw [heqgX, exp_add measurable_const (hXm.const_mul c) P (hasFiniteExp_const (φ x0 - c * x0) P)
      (hXfin.const_mul hXm P c), exp_const (φ x0 - c * x0) P, exp_const_mul hXm P hXfin c]
    ring
  rwa [hgXexp] at hmono
