import Mathlib.Tactic
import Mathlib.MeasureTheory.Measure.Typeclasses.Probability
import Mathlib.MeasureTheory.Order.Group.Lattice
import Mathlib.MeasureTheory.Function.Floor
import Chapter3Proofs

open MeasureTheory Set Filter
open scoped ENNReal Topology Classical

variable {Ω : Type*} [MeasurableSpace Ω]

/-! ## Simple Random Variables (slide "Expectations of Simple Random Variable")

**Formalization note:** `IsSimpleRV` bundles `Measurable X` together with the book's "takes
finitely many values" characterization — the book's own `X = Σ xᵢ1_{Aᵢ}` representation
implicitly needs each `Aᵢ = X⁻¹{xᵢ}` to be measurable for `P(Aᵢ)` to be meaningful, so we build
that in rather than leaving it as a silent assumption. -/

/-- A random variable is *simple* if it takes finitely many values (slide "Expectations of
Simple Random Variable"). -/
def IsSimpleRV (X : Ω → ℝ) : Prop := Measurable X ∧ (Set.range X).Finite

/-- **Expectation of a simple random variable**, via the canonical partition
`X⁻¹{x}` for `x` ranging over the (finite) values `X` takes — matching the book's primary
definition `E(X) = Σ xᵢ P(Aᵢ)` with `Aᵢ := X⁻¹{xᵢ}`. -/
noncomputable def SimpleExp (X : Ω → ℝ) (hX : IsSimpleRV X) (P : Measure Ω) : ℝ :=
  ∑ x ∈ hX.2.toFinset, x * (P (X ⁻¹' {x})).toReal

theorem IsSimpleRV.measurableSet_preimage {X : Ω → ℝ} (hX : IsSimpleRV X) (x : ℝ) :
    MeasurableSet (X ⁻¹' {x}) := hX.1 (measurableSet_singleton x)

/-- **Bridge lemma**: `SimpleExp` computed on *any* finite indexed partition of `Ω` on which `X`
is piecewise constant agrees with the book's `Σ xᵢ P(Aᵢ)` formula for that partition — this is
the workhorse used below for linearity/order/independence via the common-refinement argument
(`{Aᵢ ∩ Bⱼ}`), matching the book's own proof technique exactly. -/
theorem simpleExp_eq_sum {ι : Type*} {X : Ω → ℝ} (hX : IsSimpleRV X) (P : Measure Ω)
    [IsProbabilityMeasure P] (s : Finset ι) (A : ι → Set Ω) (x : ι → ℝ)
    (hne : ∀ i ∈ s, (A i).Nonempty)
    (hA : ∀ i ∈ s, MeasurableSet (A i))
    (hdisj : (s : Set ι).PairwiseDisjoint A)
    (hcov : ⋃ i ∈ s, A i = Set.univ)
    (hX_eq : ∀ i ∈ s, ∀ ω ∈ A i, X ω = x i) :
    SimpleExp X hX P = ∑ i ∈ s, x i * (P (A i)).toReal := by
  classical
  have hmapsto : ∀ i ∈ s, x i ∈ hX.2.toFinset := by
    intro i hi
    obtain ⟨ω, hω⟩ := hne i hi
    rw [Set.Finite.mem_toFinset]
    exact ⟨ω, hX_eq i hi ω hω⟩
  have hfib := Finset.sum_fiberwise_of_maps_to hmapsto (fun i => x i * (P (A i)).toReal)
  rw [← hfib]
  unfold SimpleExp
  refine Finset.sum_congr rfl fun v _ => ?_
  have hcongr : ∑ i ∈ s.filter (fun i => x i = v), x i * (P (A i)).toReal
      = ∑ i ∈ s.filter (fun i => x i = v), v * (P (A i)).toReal :=
    Finset.sum_congr rfl fun i hi => by rw [(Finset.mem_filter.mp hi).2]
  rw [hcongr, ← Finset.mul_sum]
  congr 1
  have hunion : ⋃ i ∈ s.filter (fun i => x i = v), A i = X ⁻¹' {v} := by
    ext ω
    simp only [mem_iUnion, Finset.mem_filter, mem_preimage, mem_singleton_iff]
    constructor
    · rintro ⟨i, ⟨hi, hxi⟩, hωi⟩
      rw [← hxi]; exact hX_eq i hi ω hωi
    · intro hv
      have hωmem : ω ∈ (⋃ i ∈ s, A i : Set Ω) := by rw [hcov]; trivial
      simp only [mem_iUnion] at hωmem
      obtain ⟨i, hi, hωi⟩ := hωmem
      exact ⟨i, ⟨hi, (hX_eq i hi ω hωi).symm.trans hv⟩, hωi⟩
  have hdisj' : ((s.filter (fun i => x i = v) : Finset ι) : Set ι).PairwiseDisjoint A :=
    hdisj.subset (by intro i hi; exact (Finset.mem_filter.mp hi).1)
  rw [← hunion, measure_biUnion_finset hdisj' (fun i hi => hA i (Finset.mem_filter.mp hi).1),
    ENNReal.toReal_sum (fun i _ => measure_ne_top P (A i))]

/-- **Common refinement** of two simple RVs' canonical partitions, as the book's own proofs
use (`{Aᵢ ∩ Bⱼ}`): the `(X,Y)`-value pairs that actually occur, indexing a finite,
pairwise-disjoint, covering family of nonempty measurable sets on each of which both `X` and `Y`
are constant. Defined directly (rather than existentially) so that its complement within the
full `range X × range Y` grid — the pairs whose piece is empty — is visible to callers too
(needed for `simpleExp_indep_mul`). -/
noncomputable def refineIdx {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) :
    Finset (ℝ × ℝ) :=
  (hX.2.toFinset ×ˢ hY.2.toFinset).filter (fun p => (X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2}).Nonempty)

theorem refineIdx_subset {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) :
    refineIdx hX hY ⊆ hX.2.toFinset ×ˢ hY.2.toFinset := Finset.filter_subset _ _

theorem refineIdx_nonempty {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y)
    {p : ℝ × ℝ} (hp : p ∈ refineIdx hX hY) : (X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2}).Nonempty :=
  (Finset.mem_filter.mp hp).2

theorem refineIdx_compl_empty {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y)
    {p : ℝ × ℝ} (hpmem : p ∈ hX.2.toFinset ×ˢ hY.2.toFinset) (hp : p ∉ refineIdx hX hY) :
    X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2} = ∅ := by
  by_contra hne
  exact hp (Finset.mem_filter.mpr ⟨hpmem, Set.nonempty_iff_ne_empty.mpr hne⟩)

theorem refineIdx_disjoint {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) :
    ((refineIdx hX hY : Finset (ℝ × ℝ)) : Set (ℝ × ℝ)).PairwiseDisjoint
      (fun p => X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2}) := by
  intro p _ q _ hpq
  simp only [Function.onFun, Set.disjoint_left]
  rintro ω ⟨hXp, hYp⟩ ⟨hXq, hYq⟩
  simp only [mem_preimage, mem_singleton_iff] at hXp hYp hXq hYq
  exact hpq (Prod.ext (hXp ▸ hXq) (hYp ▸ hYq))

theorem refineIdx_cover {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) :
    ⋃ p ∈ refineIdx hX hY, X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2} = Set.univ := by
  classical
  ext ω
  simp only [mem_iUnion, mem_univ, iff_true]
  refine ⟨(X ω, Y ω), ?_, ?_⟩
  · rw [refineIdx, Finset.mem_filter]
    exact ⟨Finset.mem_product.mpr ⟨hX.2.mem_toFinset.mpr ⟨ω, rfl⟩,
      hY.2.mem_toFinset.mpr ⟨ω, rfl⟩⟩, ω, rfl, rfl⟩
  · exact ⟨rfl, rfl⟩

theorem refineIdx_val {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) {p : ℝ × ℝ}
    (hp : p ∈ refineIdx hX hY) (ω : Ω) (hω : ω ∈ X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2}) :
    X ω = p.1 ∧ Y ω = p.2 := by
  simpa using hω

/-- Linear combinations of simple RVs are simple. -/
theorem IsSimpleRV.linearComb {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) (a b : ℝ) :
    IsSimpleRV (fun ω => a * X ω + b * Y ω) := by
  refine ⟨(hX.1.const_mul a).add (hY.1.const_mul b), ?_⟩
  apply Set.Finite.subset ((hX.2.prod hY.2).image (fun p : ℝ × ℝ => a * p.1 + b * p.2))
  rintro _ ⟨ω, rfl⟩
  exact ⟨(X ω, Y ω), ⟨⟨ω, rfl⟩, ⟨ω, rfl⟩⟩, rfl⟩

/-- Products of simple RVs are simple. -/
theorem IsSimpleRV.mul' {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) :
    IsSimpleRV (fun ω => X ω * Y ω) := by
  refine ⟨hX.1.mul hY.1, ?_⟩
  apply Set.Finite.subset ((hX.2.prod hY.2).image (fun p : ℝ × ℝ => p.1 * p.2))
  rintro _ ⟨ω, rfl⟩
  exact ⟨(X ω, Y ω), ⟨⟨ω, rfl⟩, ⟨ω, rfl⟩⟩, rfl⟩

/-- **Linearity** (slide "Property of Expectations: Linearity"), via the common-refinement
argument exactly as the book proves it: `aX+bY = Σᵢⱼ(axᵢ+byⱼ)1_{Aᵢ∩Bⱼ}`. -/
theorem simpleExp_linear {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) (a b : ℝ)
    (P : Measure Ω) [IsProbabilityMeasure P] :
    SimpleExp (fun ω => a * X ω + b * Y ω) (hX.linearComb hY a b) P
      = a * SimpleExp X hX P + b * SimpleExp Y hY P := by
  set s := refineIdx hX hY
  set C : ℝ × ℝ → Set Ω := fun p => X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2}
  have hne := fun p (hp : p ∈ s) => refineIdx_nonempty hX hY hp
  have hA : ∀ p ∈ s, MeasurableSet (C p) :=
    fun p _ => (hX.measurableSet_preimage p.1).inter (hY.measurableSet_preimage p.2)
  have hdisj := refineIdx_disjoint hX hY
  have hcov := refineIdx_cover hX hY
  have hval := fun p (hp : p ∈ s) ω hω => refineIdx_val hX hY hp ω hω
  have hZ : SimpleExp (fun ω => a * X ω + b * Y ω) (hX.linearComb hY a b) P
      = ∑ p ∈ s, (a * p.1 + b * p.2) * (P (C p)).toReal :=
    simpleExp_eq_sum (hX.linearComb hY a b) P s C (fun p => a * p.1 + b * p.2) hne hA hdisj hcov
      (fun p hp ω hωp => by rw [(hval p hp ω hωp).1, (hval p hp ω hωp).2])
  have hXeq : SimpleExp X hX P = ∑ p ∈ s, p.1 * (P (C p)).toReal :=
    simpleExp_eq_sum hX P s C Prod.fst hne hA hdisj hcov (fun p hp ω hωp => (hval p hp ω hωp).1)
  have hYeq : SimpleExp Y hY P = ∑ p ∈ s, p.2 * (P (C p)).toReal :=
    simpleExp_eq_sum hY P s C Prod.snd hne hA hdisj hcov (fun p hp ω hωp => (hval p hp ω hωp).2)
  rw [hZ, hXeq, hYeq, Finset.mul_sum, Finset.mul_sum, ← Finset.sum_add_distrib]
  exact Finset.sum_congr rfl fun p _ => by ring

/-- **Order Preserving** (slide): if `X ≤ Y` pointwise, `E(X) ≤ E(Y)`. -/
theorem simpleExp_mono {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y)
    (hXY : ∀ ω, X ω ≤ Y ω) (P : Measure Ω) [IsProbabilityMeasure P] :
    SimpleExp X hX P ≤ SimpleExp Y hY P := by
  set s := refineIdx hX hY
  set C : ℝ × ℝ → Set Ω := fun p => X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2}
  have hne := fun p (hp : p ∈ s) => refineIdx_nonempty hX hY hp
  have hA : ∀ p ∈ s, MeasurableSet (C p) :=
    fun p _ => (hX.measurableSet_preimage p.1).inter (hY.measurableSet_preimage p.2)
  have hdisj := refineIdx_disjoint hX hY
  have hcov := refineIdx_cover hX hY
  have hval := fun p (hp : p ∈ s) ω hω => refineIdx_val hX hY hp ω hω
  have hXeq : SimpleExp X hX P = ∑ p ∈ s, p.1 * (P (C p)).toReal :=
    simpleExp_eq_sum hX P s C Prod.fst hne hA hdisj hcov (fun p hp ω hωp => (hval p hp ω hωp).1)
  have hYeq : SimpleExp Y hY P = ∑ p ∈ s, p.2 * (P (C p)).toReal :=
    simpleExp_eq_sum hY P s C Prod.snd hne hA hdisj hcov (fun p hp ω hωp => (hval p hp ω hωp).2)
  rw [hXeq, hYeq]
  refine Finset.sum_le_sum fun p hp => ?_
  obtain ⟨ω, hω⟩ := hne p hp
  have : p.1 ≤ p.2 := (hval p hp ω hω).1 ▸ (hval p hp ω hω).2 ▸ hXY ω
  exact mul_le_mul_of_nonneg_right this ENNReal.toReal_nonneg

/-- The absolute value of a simple RV is simple. -/
theorem IsSimpleRV.abs' {X : Ω → ℝ} (hX : IsSimpleRV X) : IsSimpleRV (fun ω => |X ω|) :=
  ⟨hX.1.abs, (hX.2.image abs).subset (by rintro _ ⟨ω, rfl⟩; exact ⟨X ω, ⟨ω, rfl⟩, rfl⟩)⟩

/-- `SimpleExp` depends only on the underlying function, not on the particular `IsSimpleRV`
proof term supplied (both sides being proofs of the same `Prop`, by proof irrelevance). -/
theorem simpleExp_congr {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y) (h : X = Y)
    (P : Measure Ω) : SimpleExp X hX P = SimpleExp Y hY P := by
  subst h; rfl

/-- Scalar multiples of simple RVs are simple (needed for `exp_const_mul`'s nonnegative-RV
building block `nnExp_const_mul` below). -/
theorem IsSimpleRV.const_mul {X : Ω → ℝ} (hX : IsSimpleRV X) (c : ℝ) :
    IsSimpleRV (fun ω => c * X ω) := by
  refine ⟨hX.1.const_mul c, ?_⟩
  apply Set.Finite.subset (hX.2.image (fun x => c * x))
  rintro _ ⟨ω, rfl⟩
  exact ⟨X ω, ⟨ω, rfl⟩, rfl⟩

/-- Scalar multiplication of a simple RV scales its expectation, via `simpleExp_linear` with
`a=c,b=0` (same `b=0` trick as `simpleExp_neg` just below). -/
theorem simpleExp_const_mul {X : Ω → ℝ} (hX : IsSimpleRV X) (c : ℝ)
    (P : Measure Ω) [IsProbabilityMeasure P] :
    SimpleExp (fun ω => c * X ω) (hX.const_mul c) P = c * SimpleExp X hX P := by
  have hlin := simpleExp_linear hX hX c 0 P
  have heq : (fun ω => c * X ω + 0 * X ω) = (fun ω => c * X ω) := by funext ω; ring
  rw [simpleExp_congr (hX.linearComb hX c 0) (hX.const_mul c) heq P] at hlin
  linarith [hlin]

/-- Negation of a simple RV negates its expectation, via `simpleExp_linear` with `a=-1,b=0`. -/
theorem simpleExp_neg {X : Ω → ℝ} (hX : IsSimpleRV X) (hneg : IsSimpleRV (fun ω => -X ω))
    (P : Measure Ω) [IsProbabilityMeasure P] :
    SimpleExp (fun ω => -X ω) hneg P = -SimpleExp X hX P := by
  have hlin := simpleExp_linear hX hX (-1) 0 P
  have heq : (fun ω => (-1 : ℝ) * X ω + 0 * X ω) = (fun ω => -X ω) := by funext ω; ring
  rw [simpleExp_congr (hX.linearComb hX (-1) 0) hneg heq P] at hlin
  linarith [hlin]

/-- **Triangle inequality** (slide): `|E(X)| ≤ E(|X|)`, via order preservation applied to
`-|X| ≤ X ≤ |X|`. -/
theorem simpleExp_abs_le {X : Ω → ℝ} (hX : IsSimpleRV X) (P : Measure Ω)
    [IsProbabilityMeasure P] : |SimpleExp X hX P| ≤ SimpleExp (fun ω => |X ω|) hX.abs' P := by
  have hneg : IsSimpleRV (fun ω => -X ω) :=
    ⟨hX.1.neg, (hX.2.image Neg.neg).subset (by rintro _ ⟨ω, rfl⟩; exact ⟨X ω, ⟨ω, rfl⟩, rfl⟩)⟩
  have h1 : SimpleExp (fun ω => -X ω) hneg P ≤ SimpleExp (fun ω => |X ω|) hX.abs' P :=
    simpleExp_mono hneg hX.abs' (fun ω => neg_le_abs (X ω)) P
  have h2 : SimpleExp X hX P ≤ SimpleExp (fun ω => |X ω|) hX.abs' P :=
    simpleExp_mono hX hX.abs' (fun ω => le_abs_self (X ω)) P
  rw [simpleExp_neg hX hneg P] at h1
  rw [abs_le]
  exact ⟨by linarith, h2⟩

/-- The canonical partition `{X⁻¹{x} : x ∈ range X}` is pairwise disjoint. -/
theorem IsSimpleRV.canonical_disjoint {X : Ω → ℝ} (hX : IsSimpleRV X) :
    (hX.2.toFinset : Set ℝ).PairwiseDisjoint (fun x => X ⁻¹' {x}) := by
  intro x _ y _ hxy
  simp only [Function.onFun, Set.disjoint_left, mem_preimage, mem_singleton_iff]
  intro ω hωx hωy
  exact hxy (hωx ▸ hωy)

/-- The canonical partition `{X⁻¹{x} : x ∈ range X}` covers `Ω`. -/
theorem IsSimpleRV.canonical_cover {X : Ω → ℝ} (hX : IsSimpleRV X) :
    ⋃ x ∈ hX.2.toFinset, X ⁻¹' {x} = Set.univ := by
  ext ω
  simp only [mem_iUnion, mem_univ, iff_true]
  exact ⟨X ω, hX.2.mem_toFinset.mpr ⟨ω, rfl⟩, rfl⟩

/-- A measurable function of a simple RV is simple. -/
theorem IsSimpleRV.comp' {X : Ω → ℝ} (hX : IsSimpleRV X) {f : ℝ → ℝ} (hf : Measurable f) :
    IsSimpleRV (fun ω => f (X ω)) :=
  ⟨hf.comp hX.1, (hX.2.image f).subset (by rintro _ ⟨ω, rfl⟩; exact ⟨X ω, ⟨ω, rfl⟩, rfl⟩)⟩

/-- **Functions of Simple Random Variables** (slide): `E(f(X)) = Σ f(xᵢ) P(Aᵢ)`. -/
theorem simpleExp_comp {X : Ω → ℝ} (hX : IsSimpleRV X) {f : ℝ → ℝ} (hf : Measurable f)
    (P : Measure Ω) [IsProbabilityMeasure P] :
    SimpleExp (fun ω => f (X ω)) (hX.comp' hf) P
      = ∑ x ∈ hX.2.toFinset, f x * (P (X ⁻¹' {x})).toReal := by
  have hne : ∀ x ∈ hX.2.toFinset, (X ⁻¹' {x}).Nonempty := fun x hx => hX.2.mem_toFinset.mp hx
  exact simpleExp_eq_sum (hX.comp' hf) P hX.2.toFinset (fun x => X ⁻¹' {x}) f hne
    (fun x _ => hX.measurableSet_preimage x) hX.canonical_disjoint hX.canonical_cover
    (fun x _ ω hω => by
      simp only [mem_preimage, mem_singleton_iff] at hω; rw [hω])

/-! ## Expectation and Independence (simple RVs) -/

/-- Pairwise independence of two random variables, via the Borel-set characterization (matching
`Chapter3Proofs.indep_iff_of_le`'s conclusion). -/
def IndepPair (P : Measure Ω) (X Y : Ω → ℝ) : Prop :=
  ∀ A B : Set ℝ, MeasurableSet A → MeasurableSet B →
    P (X ⁻¹' A ∩ Y ⁻¹' B) = P (X ⁻¹' A) * P (Y ⁻¹' B)

/-- **Expectation and Independence** (slide): if `X, Y` are simple and `X ⊥ Y`,
`E(XY) = E(X)E(Y)`. -/
theorem simpleExp_indep_mul {X Y : Ω → ℝ} (hX : IsSimpleRV X) (hY : IsSimpleRV Y)
    (P : Measure Ω) [IsProbabilityMeasure P] (hindep : IndepPair P X Y) :
    SimpleExp (fun ω => X ω * Y ω) (hX.mul' hY) P = SimpleExp X hX P * SimpleExp Y hY P := by
  classical
  set s := refineIdx hX hY
  set C : ℝ × ℝ → Set Ω := fun p => X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2}
  have hne := fun p (hp : p ∈ s) => refineIdx_nonempty hX hY hp
  have hA : ∀ p ∈ s, MeasurableSet (C p) :=
    fun p _ => (hX.measurableSet_preimage p.1).inter (hY.measurableSet_preimage p.2)
  have hdisj := refineIdx_disjoint hX hY
  have hcov := refineIdx_cover hX hY
  have hval := fun p (hp : p ∈ s) ω hω => refineIdx_val hX hY hp ω hω
  have hZ : SimpleExp (fun ω => X ω * Y ω) (hX.mul' hY) P
      = ∑ p ∈ s, (p.1 * p.2) * (P (C p)).toReal :=
    simpleExp_eq_sum (hX.mul' hY) P s C (fun p => p.1 * p.2) hne hA hdisj hcov
      (fun p hp ω hωp => by rw [(hval p hp ω hωp).1, (hval p hp ω hωp).2])
  -- Independence turns `(P (C p)).toReal` into the marginal product, for every `p` in the
  -- full `range X × range Y` grid — including the (now provably empty, hence zero-contributing)
  -- pairs outside `s`, which is what lets us regroup the sum over `s` into the sum over the
  -- full product below.
  have hCeq : ∀ p ∈ hX.2.toFinset ×ˢ hY.2.toFinset,
      (P (C p)).toReal = (P (X ⁻¹' {p.1})).toReal * (P (Y ⁻¹' {p.2})).toReal := by
    intro p _
    rw [hindep {p.1} {p.2} (measurableSet_singleton _) (measurableSet_singleton _),
      ENNReal.toReal_mul]
  have hfull : ∑ p ∈ s, (p.1 * p.2) * (P (C p)).toReal
      = ∑ p ∈ hX.2.toFinset ×ˢ hY.2.toFinset,
          (p.1 * p.2) * ((P (X ⁻¹' {p.1})).toReal * (P (Y ⁻¹' {p.2})).toReal) := by
    rw [Finset.sum_congr rfl (fun p hp => by rw [hCeq p ((refineIdx_subset hX hY) hp)])]
    apply Finset.sum_subset (refineIdx_subset hX hY)
    intro p hpmem hps
    have hempty : X ⁻¹' {p.1} ∩ Y ⁻¹' {p.2} = ∅ := refineIdx_compl_empty hX hY hpmem hps
    have hz : (P (X ⁻¹' {p.1})).toReal * (P (Y ⁻¹' {p.2})).toReal = 0 := by
      rw [← ENNReal.toReal_mul,
        ← hindep {p.1} {p.2} (measurableSet_singleton _) (measurableSet_singleton _), hempty,
        measure_empty]
      simp
    rw [hz, mul_zero]
  rw [hZ, hfull]
  rw [show (∑ p ∈ hX.2.toFinset ×ˢ hY.2.toFinset,
        p.1 * p.2 * ((P (X ⁻¹' {p.1})).toReal * (P (Y ⁻¹' {p.2})).toReal))
      = ∑ i ∈ hX.2.toFinset, ∑ j ∈ hY.2.toFinset,
          i * j * ((P (X ⁻¹' {i})).toReal * (P (Y ⁻¹' {j})).toReal) from
    Finset.sum_product' hX.2.toFinset hY.2.toFinset
      (fun i j => i * j * ((P (X ⁻¹' {i})).toReal * (P (Y ⁻¹' {j})).toReal))]
  unfold SimpleExp
  rw [Finset.sum_mul_sum]
  exact Finset.sum_congr rfl fun i _ => Finset.sum_congr rfl fun j _ => by ring

/-- `simpleExp_eq_sum` without the nonemptiness hypothesis on each piece (empty pieces
contribute `0` to both sides regardless, which this derives by filtering them out first). -/
theorem simpleExp_eq_sum' {ι : Type*} {X : Ω → ℝ} (hX : IsSimpleRV X) (P : Measure Ω)
    [IsProbabilityMeasure P] (s : Finset ι) (A : ι → Set Ω) (x : ι → ℝ)
    (hA : ∀ i ∈ s, MeasurableSet (A i))
    (hdisj : (s : Set ι).PairwiseDisjoint A)
    (hcov : ⋃ i ∈ s, A i = Set.univ)
    (hX_eq : ∀ i ∈ s, ∀ ω ∈ A i, X ω = x i) :
    SimpleExp X hX P = ∑ i ∈ s, x i * (P (A i)).toReal := by
  classical
  set s' := s.filter (fun i => (A i).Nonempty) with hs'
  have hne' : ∀ i ∈ s', (A i).Nonempty := fun i hi => (Finset.mem_filter.mp hi).2
  have hA' : ∀ i ∈ s', MeasurableSet (A i) := fun i hi => hA i (Finset.mem_filter.mp hi).1
  have hdisj' : (s' : Set ι).PairwiseDisjoint A :=
    hdisj.subset (by intro i hi; exact (Finset.mem_filter.mp hi).1)
  have hcov' : ⋃ i ∈ s', A i = Set.univ := by
    apply Set.Subset.antisymm (subset_univ _)
    rw [← hcov]
    intro ω hω
    simp only [mem_iUnion] at hω ⊢
    obtain ⟨i, hi, hωi⟩ := hω
    exact ⟨i, Finset.mem_filter.mpr ⟨hi, ⟨ω, hωi⟩⟩, hωi⟩
  have hX_eq' : ∀ i ∈ s', ∀ ω ∈ A i, X ω = x i := fun i hi => hX_eq i (Finset.mem_filter.mp hi).1
  rw [simpleExp_eq_sum hX P s' A x hne' hA' hdisj' hcov' hX_eq']
  have hsub : s' ⊆ s := Finset.filter_subset (fun i => (A i).Nonempty) s
  have hz : ∑ i ∈ s', x i * (P (A i)).toReal = ∑ i ∈ s, x i * (P (A i)).toReal := by
    apply Finset.sum_subset hsub
    intro i hi hi'
    have hAi : A i = ∅ := by
      by_contra hne''
      exact hi' (Finset.mem_filter.mpr ⟨hi, Set.nonempty_iff_ne_empty.mpr hne''⟩)
    simp [hAi]
  exact hz

/-! ## Nonnegative Random Variables (slide "Expectations of Non-Negative Random Variables") -/

/-- **Expectation of a nonnegative random variable**: the supremum of the expectations of all
simple nonnegative random variables `≤ X`, matching the book's definition exactly
(`E(X) = sup{E(Y) : Y simple, Y ≤ X}`). Valued in `ℝ≥0∞` since the slide explicitly notes the
expectation "might be infinite." -/
noncomputable def NNExp (X : Ω → ℝ) (hXnn : ∀ ω, 0 ≤ X ω) (P : Measure Ω) : ℝ≥0∞ :=
  ⨆ (Y : Ω → ℝ) (hY : IsSimpleRV Y) (_ : ∀ ω, 0 ≤ Y ω) (_ : ∀ ω, Y ω ≤ X ω),
    ENNReal.ofReal (SimpleExp Y hY P)

/-- **First, this definition does not contradict the definition for simple random variables**
(slide): if `X` is itself simple, `NNExp X = SimpleExp X`. -/
theorem nnExp_of_simple {X : Ω → ℝ} (hX : IsSimpleRV X) (hXnn : ∀ ω, 0 ≤ X ω) (P : Measure Ω)
    [IsProbabilityMeasure P] : NNExp X hXnn P = ENNReal.ofReal (SimpleExp X hX P) := by
  apply le_antisymm
  · refine iSup_le fun Y => iSup_le fun hY => iSup_le fun _ => iSup_le fun hYX => ?_
    exact ENNReal.ofReal_le_ofReal (simpleExp_mono hY hX hYX P)
  · exact le_iSup_of_le X <| le_iSup_of_le hX <| le_iSup_of_le hXnn <| le_iSup_of_le (le_refl X) <|
      le_refl _

/-- **Second, this definition still preserves orderings** (slide): if `X₁ ≤ X₂` (both
nonnegative), `NNExp X₁ ≤ NNExp X₂`. -/
theorem nnExp_mono {X₁ X₂ : Ω → ℝ} (hX₁nn : ∀ ω, 0 ≤ X₁ ω) (hX₂nn : ∀ ω, 0 ≤ X₂ ω)
    (hle : ∀ ω, X₁ ω ≤ X₂ ω) (P : Measure Ω) [IsProbabilityMeasure P] :
    NNExp X₁ hX₁nn P ≤ NNExp X₂ hX₂nn P := by
  refine iSup_le fun Y => iSup_le fun hY => iSup_le fun hYnn => iSup_le fun hYX₁ => ?_
  exact le_iSup_of_le Y <| le_iSup_of_le hY <| le_iSup_of_le hYnn <|
    le_iSup_of_le (fun ω => (hYX₁ ω).trans (hle ω)) <| le_refl _

/-! ## The Monotone Convergence Theorem -/

/-- Part (a) of MCT: a pointwise limit of measurable functions is measurable (reusing
Chapter 3's technique). -/
theorem mct_measurable {X : ℕ → Ω → ℝ} {L : Ω → ℝ} (hXm : ∀ n, Measurable (X n))
    (htends : ∀ ω, Tendsto (fun n => X n ω) atTop (𝓝 (L ω))) : Measurable L :=
  measurable_of_tendsto_metrizable hXm (tendsto_pi_nhds.mpr htends)

/-- A finite sum of convergent sequences converges to the sum of the limits (by induction on
the `Finset`, since Mathlib doesn't have this packaged for a general `Finset` directly). -/
theorem tendsto_finset_sum' {ι : Type*} (s : Finset ι) (f : ι → ℕ → ℝ) (l : ι → ℝ)
    (h : ∀ i ∈ s, Tendsto (f i) atTop (𝓝 (l i))) :
    Tendsto (fun n => ∑ i ∈ s, f i n) atTop (𝓝 (∑ i ∈ s, l i)) := by
  classical
  induction s using Finset.induction with
  | empty => simpa using tendsto_const_nhds
  | insert j t hjt ih =>
    simp only [Finset.sum_insert hjt]
    exact (h j (Finset.mem_insert_self j t)).add
      (ih (fun i hi => h i (Finset.mem_insert_of_mem hi)))

/-- **The Monotone Convergence Theorem** (slide), proved via the book's own three-part argument:
(a) `L` is measurable (`mct_measurable`, via `{L≤x}=⋂ₙ{Xₙ≤x}` — this displayed identity *is*
correct here, since `{Xₙ}` is monotone increasing so `L = sup Xₙ`, with none of the boundary
subtlety that the analogous identity in Chapter 3 had for a general (non-monotone) limit);
(b) `NNExp Xₙ` is monotone increasing with limit `≤ NNExp L` (from order preservation);
(c) the hard direction, via the `A_{i,n} := {ω∈Aᵢ : Xₙ(ω) ≥ yᵢ-ε}` construction and
`Chapter3Proofs.continuity_increasing`. -/
theorem monotone_convergence {X : ℕ → Ω → ℝ} {L : Ω → ℝ} (hXm : ∀ n, Measurable (X n))
    (hXnn : ∀ n ω, 0 ≤ X n ω) (hmono : ∀ ω, Monotone (fun n => X n ω))
    (htends : ∀ ω, Tendsto (fun n => X n ω) atTop (𝓝 (L ω)))
    (hL : Measurable L) (hLnn : ∀ ω, 0 ≤ L ω) (P : Measure Ω) [IsProbabilityMeasure P] :
    Tendsto (fun n => NNExp (X n) (hXnn n) P) atTop (𝓝 (NNExp L hLnn P)) := by
  classical
  -- `Xₙ ≤ L` pointwise, so `NNExp (Xₙ)` is monotone increasing in `n`.
  have hXL : ∀ n ω, X n ω ≤ L ω := fun n ω =>
    ge_of_tendsto (htends ω) ((eventually_ge_atTop n).mono (fun m hm => hmono ω hm))
  have hmonoNN : Monotone (fun n => NNExp (X n) (hXnn n) P) :=
    fun n m hnm => nnExp_mono (hXnn n) (hXnn m) (fun ω => hmono ω hnm) P
  have htendsSup : Tendsto (fun n => NNExp (X n) (hXnn n) P) atTop
      (𝓝 (⨆ n, NNExp (X n) (hXnn n) P)) := tendsto_atTop_iSup hmonoNN
  suffices hsup : (⨆ n, NNExp (X n) (hXnn n) P) = NNExp L hLnn P by rwa [hsup] at htendsSup
  apply le_antisymm
  · exact iSup_le fun n => nnExp_mono (hXnn n) hLnn (hXL n) P
  · refine iSup_le fun Y => iSup_le fun hY => iSup_le fun hYnn => iSup_le fun hYL => ?_
    -- Show `ENNReal.ofReal (SimpleExp Y hY P) ≤ ⨆ₙ NNExp (Xₙ)` via `∀ε>0, ... ≤ ... + ofReal ε`.
    apply ENNReal.le_of_forall_pos_le_add
    intro ε₀ hε₀ _
    set ε : ℝ := (ε₀ : ℝ) with hεdef
    have hε : 0 < ε := by exact_mod_cast hε₀
    set T := hY.2.toFinset with hT
    set A : ℝ → ℕ → Set Ω := fun i n => Y ⁻¹' {i} ∩ {ω | i - (ε : ℝ) ≤ X n ω} with hAdef
    have hAmeas : ∀ i ∈ T, ∀ n, MeasurableSet (A i n) :=
      fun i _ n => (hY.measurableSet_preimage i).inter (hXm n measurableSet_Ici)
    have hAmono : ∀ i ∈ T, Monotone (fun n => A i n) := by
      intro i _ n m hnm
      intro ω ⟨hω1, hω2⟩
      exact ⟨hω1, (hmono ω hnm).trans' hω2⟩
    have hAcover : ∀ i ∈ T, ⋃ n, A i n = Y ⁻¹' {i} := by
      intro i hi
      apply Set.Subset.antisymm
      · exact Set.iUnion_subset fun n => Set.inter_subset_left
      · intro ω hω
        simp only [mem_preimage, mem_singleton_iff] at hω
        have hLω : i - (ε : ℝ) < L ω := by
          have := hYL ω; rw [hω] at this; linarith [this]
        have hev : ∀ᶠ m in atTop, i - (ε : ℝ) < X m ω := (tendsto_order.mp (htends ω)).1 _ hLω
        obtain ⟨N, hN⟩ := hev.exists_forall_of_atTop
        exact mem_iUnion.mpr ⟨N, hω, (hN N le_rfl).le⟩
    have hPAtends : ∀ i ∈ T, Tendsto (fun n => P (A i n)) atTop (𝓝 (P (Y ⁻¹' {i}))) := by
      intro i hi
      have := continuity_increasing P (hAmono i hi)
      rwa [hAcover i hi] at this
    have hPAtendsReal : ∀ i ∈ T, Tendsto (fun n => (P (A i n)).toReal) atTop
        (𝓝 (P (Y ⁻¹' {i})).toReal) :=
      fun i hi => (ENNReal.tendsto_toReal (measure_ne_top P _)).comp (hPAtends i hi)
    have hfnTends : Tendsto (fun n => ∑ i ∈ T, max (i - ε) 0 * (P (A i n)).toReal) atTop
        (𝓝 (∑ i ∈ T, max (i - ε) 0 * (P (Y ⁻¹' {i})).toReal)) :=
      tendsto_finset_sum' T (fun i n => max (i - ε) 0 * (P (A i n)).toReal)
        (fun i => max (i - ε) 0 * (P (Y ⁻¹' {i})).toReal)
        (fun i hi => (hPAtendsReal i hi).const_mul _)
    -- Per `n`: the thresholded simple RV `Wₙ := if Xₙ ≥ Y - ε then max(Y-ε,0) else 0` is `≤ Xₙ`,
    -- giving a lower bound on `NNExp Xₙ`.
    have hstep : ∀ n, ENNReal.ofReal (∑ i ∈ T, max (i - ε) 0 * (P (A i n)).toReal)
        ≤ NNExp (X n) (hXnn n) P := by
      intro n
      set D : Set Ω := {ω | Y ω - (ε : ℝ) ≤ X n ω} with hDdef
      have hDmeas : MeasurableSet D := by
        have heq : D = (fun ω => X n ω - Y ω + ε) ⁻¹' Set.Ici 0 := by
          ext ω; simp only [hDdef, mem_setOf_eq, mem_preimage, mem_Ici]; constructor <;>
            intro h <;> linarith
        rw [heq]
        exact ((hXm n).sub hY.1).add_const ε measurableSet_Ici
      have hDiff : ∀ ω, ω ∈ D ↔ Y ω - (ε : ℝ) ≤ X n ω := fun _ => Iff.rfl
      set W : Ω → ℝ := fun ω => if ω ∈ D then max (Y ω - ε) 0 else 0 with hWdef
      have hWmeas : Measurable W :=
        Measurable.ite hDmeas ((hY.1.sub_const ε).max measurable_const) measurable_const
      have hWeval : ∀ ω, W ω = if ω ∈ D then max (Y ω - ε) 0 else 0 := fun ω => rfl
      have hWfin : (Set.range W).Finite := by
        have hfin : (insert (0 : ℝ) ((fun y => max (y - ε) 0) '' Set.range Y)).Finite :=
          (hY.2.image (fun y => max (y - ε) 0)).insert 0
        apply Set.Finite.subset hfin
        rintro _ ⟨ω, rfl⟩
        rw [hWeval]
        by_cases hωD : ω ∈ D
        · rw [if_pos hωD]
          exact Set.mem_insert_of_mem _ ⟨Y ω, ⟨ω, rfl⟩, rfl⟩
        · rw [if_neg hωD]
          exact Set.mem_insert _ _
      have hW : IsSimpleRV W := ⟨hWmeas, hWfin⟩
      have hWnn : ∀ ω, 0 ≤ W ω := by
        intro ω
        rw [hWeval]
        split
        · exact le_max_right _ _
        · exact le_refl 0
      have hWX : ∀ ω, W ω ≤ X n ω := by
        intro ω
        rw [hWeval]
        split
        · next hωD => exact max_le (by simpa [hDdef] using hωD) (hXnn n ω)
        · exact hXnn n ω
      -- Compute `SimpleExp W` via the partition `{A i n}ᵢ ∪ {Aᵢ \ A i n}ᵢ` of `Ω` (each
      -- `i ∈ T`), on which `W`'s closed-form definition directly gives the right value.
      set S : Finset (ℝ × Bool) := T ×ˢ ({true, false} : Finset Bool) with hSdef
      set B : ℝ × Bool → Set Ω := fun p => if p.2 then A p.1 n else Y ⁻¹' {p.1} \ A p.1 n
        with hBdef
      set v : ℝ × Bool → ℝ := fun p => if p.2 then max (p.1 - ε) 0 else 0 with hvdef
      have hBmeas : ∀ p ∈ S, MeasurableSet (B p) := by
        rintro ⟨i, b⟩ hp
        have hi : i ∈ T := (Finset.mem_product.mp hp).1
        rcases b with _ | _
        · exact (hY.measurableSet_preimage i).diff (hAmeas i hi n)
        · exact hAmeas i hi n
      have hAsub : ∀ i ∈ T, ∀ ω ∈ A i n, Y ω = i := fun i _ ω hω => by simpa using hω.1
      have hBval : ∀ p ∈ S, ∀ ω ∈ B p, Y ω = p.1 := by
        rintro ⟨i, b⟩ hp ω hω
        have hi : i ∈ T := (Finset.mem_product.mp hp).1
        rcases b with _ | _
        · exact (by simpa using hω.1 : Y ω = i)
        · exact hAsub i hi ω hω
      have hBdisj : (S : Set (ℝ × Bool)).PairwiseDisjoint B := by
        rintro ⟨i, bi⟩ hp ⟨j, bj⟩ hq hpq
        simp only [Function.onFun, Set.disjoint_left]
        intro ω hω hω'
        have hYi : Y ω = i := hBval (i, bi) hp ω hω
        have hYj : Y ω = j := hBval (j, bj) hq ω hω'
        have hij : i = j := hYi ▸ hYj
        subst hij
        rcases bi with _ | _ <;> rcases bj with _ | _
        · exact hpq rfl
        · exact absurd hω' hω.2
        · exact absurd hω hω'.2
        · exact hpq rfl
      have hBcover : ⋃ p ∈ S, B p = Set.univ := by
        apply Set.Subset.antisymm (subset_univ _)
        rw [← hY.canonical_cover]
        intro ω hω
        simp only [mem_iUnion] at hω ⊢
        obtain ⟨i, hi, hωi⟩ := hω
        by_cases hA : ω ∈ A i n
        · exact ⟨(i, true), Finset.mem_product.mpr ⟨hi, by simp⟩, by simpa [hBdef] using hA⟩
        · refine ⟨(i, false), Finset.mem_product.mpr ⟨hi, by simp⟩, ?_⟩
          simpa [hBdef] using ⟨hωi, hA⟩
      have hWval' : ∀ p ∈ S, ∀ ω ∈ B p, W ω = v p := by
        rintro ⟨i, b⟩ hp ω hω
        have hYω : Y ω = i := hBval (i, b) hp ω hω
        rcases b with _ | _
        · have hωA : ω ∉ A i n := ((Set.mem_diff _).mp hω).2
          have hωD : ω ∉ D := by
            rw [hDiff]
            intro hle
            rw [hYω] at hle
            exact hωA ⟨by simpa using hYω, hle⟩
          rw [hWeval, if_neg hωD]; rfl
        · have hωA : ω ∈ A i n := hω
          have hωD : ω ∈ D := by
            rw [hDiff, hYω]
            exact hωA.2
          rw [hWeval, if_pos hωD, hYω]; rfl
      have hWexp : SimpleExp W hW P = ∑ i ∈ T, max (i - ε) 0 * (P (A i n)).toReal := by
        rw [simpleExp_eq_sum' hW P S B v hBmeas hBdisj hBcover hWval']
        rw [hSdef, Finset.sum_product]
        refine Finset.sum_congr rfl fun i _ => ?_
        rw [Finset.sum_insert (by decide : (true : Bool) ∉ ({false} : Finset Bool)),
          Finset.sum_singleton]
        simp [hvdef, hBdef]
      calc ENNReal.ofReal (∑ i ∈ T, max (i - ε) 0 * (P (A i n)).toReal)
          = ENNReal.ofReal (SimpleExp W hW P) := by rw [hWexp]
        _ ≤ NNExp (X n) (hXnn n) P :=
            le_iSup_of_le W <| le_iSup_of_le hW <| le_iSup_of_le hWnn <|
              le_iSup_of_le hWX <| le_refl _
    have hfnTendsENN : Tendsto
        (fun n => ENNReal.ofReal (∑ i ∈ T, max (i - ε) 0 * (P (A i n)).toReal)) atTop
        (𝓝 (ENNReal.ofReal (∑ i ∈ T, max (i - ε) 0 * (P (Y ⁻¹' {i})).toReal))) :=
      (ENNReal.continuous_ofReal.tendsto _).comp hfnTends
    have hboundN : ENNReal.ofReal (∑ i ∈ T, max (i - ε) 0 * (P (Y ⁻¹' {i})).toReal)
        ≤ ⨆ n, NNExp (X n) (hXnn n) P :=
      le_of_tendsto' hfnTendsENN
        (fun n => (hstep n).trans (le_iSup (fun n => NNExp (X n) (hXnn n) P) n))
    have hreal : SimpleExp Y hY P - ε ≤ ∑ i ∈ T, max (i - ε) 0 * (P (Y ⁻¹' {i})).toReal := by
      have h1 : ∑ i ∈ T, (i - ε) * (P (Y ⁻¹' {i})).toReal
          ≤ ∑ i ∈ T, max (i - ε) 0 * (P (Y ⁻¹' {i})).toReal := by
        apply Finset.sum_le_sum
        intro i _
        exact mul_le_mul_of_nonneg_right (le_max_left _ _) ENNReal.toReal_nonneg
      have h2 : ∑ i ∈ T, (i - ε) * (P (Y ⁻¹' {i})).toReal
          = SimpleExp Y hY P - ε * ∑ i ∈ T, (P (Y ⁻¹' {i})).toReal := by
        unfold SimpleExp
        rw [Finset.mul_sum, ← Finset.sum_sub_distrib]
        exact Finset.sum_congr rfl fun i _ => by ring
      have h3 : ∑ i ∈ T, (P (Y ⁻¹' {i})).toReal = 1 := by
        have hadd : P (⋃ i ∈ T, Y ⁻¹' {i}) = ∑ i ∈ T, P (Y ⁻¹' {i}) :=
          measure_biUnion_finset hY.canonical_disjoint (fun i _ => hY.measurableSet_preimage i)
        rw [hY.canonical_cover, measure_univ] at hadd
        rw [← ENNReal.toReal_sum (fun i _ => measure_ne_top P _), ← hadd, ENNReal.toReal_one]
      rw [h2, h3, mul_one] at h1
      linarith
    have hfinal : ENNReal.ofReal (SimpleExp Y hY P)
        ≤ ENNReal.ofReal (SimpleExp Y hY P - ε) + ENNReal.ofReal ε := by
      rcases le_or_gt 0 (SimpleExp Y hY P - ε) with h | h
      · rw [← ENNReal.ofReal_add h hε.le, sub_add_cancel]
      · rw [ENNReal.ofReal_of_nonpos h.le, zero_add]
        exact ENNReal.ofReal_le_ofReal (by linarith)
    calc ENNReal.ofReal (SimpleExp Y hY P)
        ≤ ENNReal.ofReal (SimpleExp Y hY P - ε) + ENNReal.ofReal ε := hfinal
      _ ≤ ENNReal.ofReal (∑ i ∈ T, max (i - ε) 0 * (P (Y ⁻¹' {i})).toReal) + ENNReal.ofReal ε := by
          gcongr
      _ ≤ (⨆ n, NNExp (X n) (hXnn n) P) + ENNReal.ofReal ε := by gcongr
      _ = (⨆ n, NNExp (X n) (hXnn n) P) + (ε₀ : ℝ≥0∞) := by rw [hεdef, ENNReal.ofReal_coe_nnreal]

/-! ## Nonnegative RVs as a Limit of Simple RVs -/

/-- **`Ψₙ(X)`** (slide "Non-Negative Random Variables as a Limit of Simple Random Variables"):
the dyadic truncation `min(n, ⌊X·2ⁿ⌋/2ⁿ)` — equals `n` when `X ≥ n`, and `k/2ⁿ` on
`k/2ⁿ ≤ X < (k+1)/2ⁿ` otherwise, matching the slide's two-case definition exactly. -/
noncomputable def psi (n : ℕ) (X : Ω → ℝ) : Ω → ℝ :=
  fun ω => min (n : ℝ) (⌊X ω * 2 ^ n⌋ / (2 : ℝ) ^ n)

theorem psi_measurable {n : ℕ} {X : Ω → ℝ} (hX : Measurable X) : Measurable (psi n X) := by
  unfold psi; fun_prop

theorem psi_finite (n : ℕ) {X : Ω → ℝ} (hXnn : ∀ ω, 0 ≤ X ω) :
    (Set.range (psi n X)).Finite := by
  apply Set.Finite.subset
    (((Set.finite_Icc (0 : ℤ) ((n : ℤ) * 2 ^ n)).image (fun k : ℤ => (k : ℝ) / 2 ^ n)))
  rintro _ ⟨ω, rfl⟩
  unfold psi
  rcases le_or_gt (n : ℝ) (⌊X ω * 2 ^ n⌋ / (2 : ℝ) ^ n) with h | h
  · refine ⟨(n : ℤ) * 2 ^ n, ⟨by positivity, le_refl _⟩, ?_⟩
    rw [min_eq_left h]
    push_cast
    rw [mul_div_assoc, div_self (by positivity : (2 : ℝ) ^ n ≠ 0), mul_one]
  · refine ⟨⌊X ω * 2 ^ n⌋, ⟨?_, ?_⟩, ?_⟩
    · exact Int.floor_nonneg.mpr (mul_nonneg (hXnn ω) (by positivity))
    · have hlt : (⌊X ω * 2 ^ n⌋ : ℝ) < ((n : ℤ) * 2 ^ n : ℤ) := by
        have h2 := (div_lt_iff₀ (by positivity : (0 : ℝ) < 2 ^ n)).mp h
        push_cast
        linarith
      exact_mod_cast hlt.le
    · rw [min_eq_right h.le]

theorem IsSimpleRV.psi' (n : ℕ) {X : Ω → ℝ} (hX : Measurable X) (hXnn : ∀ ω, 0 ≤ X ω) :
    IsSimpleRV (psi n X) := ⟨psi_measurable hX, psi_finite n hXnn⟩

theorem psi_nonneg (n : ℕ) {X : Ω → ℝ} (hXnn : ∀ ω, 0 ≤ X ω) (ω : Ω) : 0 ≤ psi n X ω := by
  unfold psi
  have h1 : (0 : ℝ) ≤ (⌊X ω * 2 ^ n⌋ : ℝ) := by
    exact_mod_cast Int.floor_nonneg.mpr (mul_nonneg (hXnn ω) (by positivity))
  exact le_min (Nat.cast_nonneg n) (div_nonneg h1 (by positivity))

theorem psi_le (n : ℕ) (X : Ω → ℝ) (ω : Ω) : psi n X ω ≤ X ω := by
  unfold psi
  refine min_le_iff.mpr ?_
  by_cases h : (n : ℝ) ≤ X ω
  · exact Or.inl h
  · right
    rw [div_le_iff₀ (by positivity : (0 : ℝ) < 2 ^ n)]
    exact (Int.floor_le _).trans_eq (by ring)

/-- The dyadic truncations refine as `n` increases: `⌊x·2ⁿ⌋/2ⁿ ≤ ⌊x·2ⁿ⁺¹⌋/2ⁿ⁺¹`. -/
theorem floor_dyadic_mono (x : ℝ) (n : ℕ) :
    (⌊x * 2 ^ n⌋ : ℝ) / 2 ^ n ≤ (⌊x * 2 ^ (n + 1)⌋ : ℝ) / 2 ^ (n + 1) := by
  have key : (2 * ⌊x * 2 ^ n⌋ : ℤ) ≤ ⌊x * 2 ^ (n + 1)⌋ := by
    apply Int.le_floor.mpr
    have h1 := Int.floor_le (x * 2 ^ n)
    push_cast
    rw [pow_succ]
    nlinarith
  have hkeyR : (2 : ℝ) * ⌊x * 2 ^ n⌋ ≤ (⌊x * 2 ^ (n + 1)⌋ : ℝ) := by exact_mod_cast key
  have hp : (0 : ℝ) < 2 ^ n := by positivity
  rw [div_le_div_iff₀ hp (by positivity : (0 : ℝ) < 2 ^ (n + 1))]
  calc (⌊x * 2 ^ n⌋ : ℝ) * 2 ^ (n + 1) = (2 * ⌊x * 2 ^ n⌋) * 2 ^ n := by rw [pow_succ]; ring
    _ ≤ (⌊x * 2 ^ (n + 1)⌋ : ℝ) * 2 ^ n := by gcongr

theorem psi_mono (X : Ω → ℝ) (ω : Ω) : Monotone (fun n => psi n X ω) :=
  monotone_nat_of_le_succ fun n =>
    inf_le_inf (by exact_mod_cast Nat.le_succ n) (floor_dyadic_mono (X ω) n)

/-- `Ψₙ(X)(ω) → X(ω)` as `n → ∞` (slide, property 4). -/
theorem psi_tendsto (X : Ω → ℝ) (ω : Ω) : Tendsto (fun n => psi n X ω) atTop (𝓝 (X ω)) := by
  have hlow : ∀ᶠ n : ℕ in atTop, X ω - (1 : ℝ) / 2 ^ n ≤ psi n X ω := by
    filter_upwards [eventually_gt_atTop ⌈X ω⌉₊] with n hn
    have hnX : X ω < (n : ℝ) := lt_of_le_of_lt (Nat.le_ceil (X ω)) (by exact_mod_cast hn)
    unfold psi
    have hYn : (⌊X ω * 2 ^ n⌋ : ℝ) / 2 ^ n ≤ n := by
      rw [div_le_iff₀ (by positivity : (0 : ℝ) < 2 ^ n)]
      have h1 : (⌊X ω * 2 ^ n⌋ : ℝ) ≤ X ω * 2 ^ n := Int.floor_le _
      have h2 : X ω * 2 ^ n < n * 2 ^ n := mul_lt_mul_of_pos_right hnX (by positivity)
      linarith
    rw [min_eq_right hYn]
    have key : X ω * 2 ^ n - 1 ≤ (⌊X ω * 2 ^ n⌋ : ℝ) := by
      linarith [Int.lt_floor_add_one (X ω * 2 ^ n)]
    rw [show X ω - (1 : ℝ) / 2 ^ n = (X ω * 2 ^ n - 1) / 2 ^ n by field_simp]
    exact (div_le_div_iff_of_pos_right (by positivity : (0 : ℝ) < 2 ^ n)).mpr key
  have htendsLow : Tendsto (fun n : ℕ => X ω - (1 : ℝ) / 2 ^ n) atTop (𝓝 (X ω)) := by
    have h0 : Tendsto (fun n : ℕ => ((1 : ℝ) / 2) ^ n) atTop (𝓝 0) :=
      tendsto_pow_atTop_nhds_zero_of_lt_one (by norm_num) (by norm_num)
    have h1 : Tendsto (fun n : ℕ => X ω - ((1 : ℝ) / 2) ^ n) atTop (𝓝 (X ω)) := by
      simpa using Tendsto.const_sub (X ω) h0
    have heq : (fun n : ℕ => X ω - ((1 : ℝ) / 2) ^ n) = (fun n : ℕ => X ω - (1 : ℝ) / 2 ^ n) := by
      funext n; rw [div_pow, one_pow]
    rwa [heq] at h1
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' htendsLow tendsto_const_nhds hlow
    (Filter.Eventually.of_forall (fun n => psi_le n X ω))

/-! ## Properties of Expectations of Non-Negative Random Variables -/

/-- A simple RV with nonnegative values has nonnegative (simple) expectation. -/
theorem simpleExp_nonneg {X : Ω → ℝ} (hX : IsSimpleRV X) (hXnn : ∀ ω, 0 ≤ X ω) (P : Measure Ω)
    [IsProbabilityMeasure P] : 0 ≤ SimpleExp X hX P := by
  unfold SimpleExp
  apply Finset.sum_nonneg
  intro x hx
  obtain ⟨ω, hω⟩ := hX.2.mem_toFinset.mp hx
  exact mul_nonneg (hω ▸ hXnn ω) ENNReal.toReal_nonneg

/-- **Linearity** for nonnegative RVs (slide), via `Ψₙ(X)→X`, `Ψₙ(Y)→Y`, the Monotone
Convergence Theorem, and simple-RV linearity (`simpleExp_linear`). -/
theorem nnExp_linear {X Y : Ω → ℝ} (hXm : Measurable X) (hYm : Measurable Y)
    (hXnn : ∀ ω, 0 ≤ X ω) (hYnn : ∀ ω, 0 ≤ Y ω) {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (P : Measure Ω) [IsProbabilityMeasure P]
    (hABnn : ∀ ω, 0 ≤ a * X ω + b * Y ω) :
    NNExp (fun ω => a * X ω + b * Y ω) hABnn P
      = ENNReal.ofReal a * NNExp X hXnn P + ENNReal.ofReal b * NNExp Y hYnn P := by
  have hXtends : Tendsto (fun n => NNExp (psi n X) (psi_nonneg n hXnn) P) atTop
      (𝓝 (NNExp X hXnn P)) :=
    monotone_convergence (fun n => psi_measurable hXm) (psi_nonneg · hXnn)
      (fun ω => psi_mono X ω) (fun ω => psi_tendsto X ω) hXm hXnn P
  have hYtends : Tendsto (fun n => NNExp (psi n Y) (psi_nonneg n hYnn) P) atTop
      (𝓝 (NNExp Y hYnn P)) :=
    monotone_convergence (fun n => psi_measurable hYm) (psi_nonneg · hYnn)
      (fun ω => psi_mono Y ω) (fun ω => psi_tendsto Y ω) hYm hYnn P
  have hZnn : ∀ n ω, 0 ≤ a * psi n X ω + b * psi n Y ω := fun n ω =>
    add_nonneg (mul_nonneg ha.le (psi_nonneg n hXnn ω)) (mul_nonneg hb.le (psi_nonneg n hYnn ω))
  have hZmono : ∀ ω, Monotone (fun n => a * psi n X ω + b * psi n Y ω) := by
    intro ω n m hnm
    exact add_le_add (mul_le_mul_of_nonneg_left (psi_mono X ω hnm) ha.le)
      (mul_le_mul_of_nonneg_left (psi_mono Y ω hnm) hb.le)
  have hZtends : ∀ ω, Tendsto (fun n => a * psi n X ω + b * psi n Y ω) atTop
      (𝓝 (a * X ω + b * Y ω)) :=
    fun ω => ((psi_tendsto X ω).const_mul a).add ((psi_tendsto Y ω).const_mul b)
  have hZm : ∀ n, Measurable (fun ω => a * psi n X ω + b * psi n Y ω) :=
    fun n => (psi_measurable hXm |>.const_mul a).add (psi_measurable hYm |>.const_mul b)
  have hABm : Measurable (fun ω => a * X ω + b * Y ω) := (hXm.const_mul a).add (hYm.const_mul b)
  have hZtendsNN : Tendsto (fun n => NNExp (fun ω => a * psi n X ω + b * psi n Y ω) (hZnn n) P)
      atTop (𝓝 (NNExp (fun ω => a * X ω + b * Y ω) hABnn P)) :=
    monotone_convergence hZm hZnn hZmono hZtends hABm hABnn P
  have hZsimple : ∀ n, IsSimpleRV (fun ω => a * psi n X ω + b * psi n Y ω) :=
    fun n => (IsSimpleRV.psi' n hXm hXnn).linearComb (IsSimpleRV.psi' n hYm hYnn) a b
  have hZeq : ∀ n, NNExp (fun ω => a * psi n X ω + b * psi n Y ω) (hZnn n) P
      = ENNReal.ofReal a * NNExp (psi n X) (psi_nonneg n hXnn) P
        + ENNReal.ofReal b * NNExp (psi n Y) (psi_nonneg n hYnn) P := by
    intro n
    rw [nnExp_of_simple (hZsimple n) (hZnn n) P,
      simpleExp_congr (hZsimple n) ((IsSimpleRV.psi' n hXm hXnn).linearComb (IsSimpleRV.psi' n hYm hYnn) a b) rfl P,
      simpleExp_linear (IsSimpleRV.psi' n hXm hXnn) (IsSimpleRV.psi' n hYm hYnn) a b P,
      nnExp_of_simple (IsSimpleRV.psi' n hXm hXnn) (psi_nonneg n hXnn) P,
      nnExp_of_simple (IsSimpleRV.psi' n hYm hYnn) (psi_nonneg n hYnn) P,
      ENNReal.ofReal_add
        (mul_nonneg ha.le (simpleExp_nonneg (IsSimpleRV.psi' n hXm hXnn) (psi_nonneg n hXnn) P))
        (mul_nonneg hb.le (simpleExp_nonneg (IsSimpleRV.psi' n hYm hYnn) (psi_nonneg n hYnn) P)),
      ENNReal.ofReal_mul ha.le, ENNReal.ofReal_mul hb.le]
  simp_rw [hZeq] at hZtendsNN
  have hRHStends : Tendsto (fun n => ENNReal.ofReal a * NNExp (psi n X) (psi_nonneg n hXnn) P
      + ENNReal.ofReal b * NNExp (psi n Y) (psi_nonneg n hYnn) P) atTop
      (𝓝 (ENNReal.ofReal a * NNExp X hXnn P + ENNReal.ofReal b * NNExp Y hYnn P)) :=
    (ENNReal.Tendsto.const_mul hXtends (Or.inr ENNReal.ofReal_ne_top)).add
      (ENNReal.Tendsto.const_mul hYtends (Or.inr ENNReal.ofReal_ne_top))
  exact tendsto_nhds_unique hZtendsNN hRHStends

/-- **Scalar multiplication** for nonnegative RVs (the `Y := X, b := 0` specialization of
`nnExp_linear`'s own proof shape, single-sequence instead of two). -/
theorem nnExp_const_mul {X : Ω → ℝ} (hXm : Measurable X) (hXnn : ∀ ω, 0 ≤ X ω) {c : ℝ}
    (hc : 0 ≤ c) (P : Measure Ω) [IsProbabilityMeasure P] (hcXnn : ∀ ω, 0 ≤ c * X ω) :
    NNExp (fun ω => c * X ω) hcXnn P = ENNReal.ofReal c * NNExp X hXnn P := by
  have hXtends : Tendsto (fun n => NNExp (psi n X) (psi_nonneg n hXnn) P) atTop
      (𝓝 (NNExp X hXnn P)) :=
    monotone_convergence (fun n => psi_measurable hXm) (psi_nonneg · hXnn)
      (fun ω => psi_mono X ω) (fun ω => psi_tendsto X ω) hXm hXnn P
  have hZnn : ∀ n ω, 0 ≤ c * psi n X ω := fun n ω => mul_nonneg hc (psi_nonneg n hXnn ω)
  have hZmono : ∀ ω, Monotone (fun n => c * psi n X ω) := fun ω n m hnm =>
    mul_le_mul_of_nonneg_left (psi_mono X ω hnm) hc
  have hZtends : ∀ ω, Tendsto (fun n => c * psi n X ω) atTop (𝓝 (c * X ω)) :=
    fun ω => (psi_tendsto X ω).const_mul c
  have hZm : ∀ n, Measurable (fun ω => c * psi n X ω) := fun n => (psi_measurable hXm).const_mul c
  have hcXm : Measurable (fun ω => c * X ω) := hXm.const_mul c
  have hZtendsNN : Tendsto (fun n => NNExp (fun ω => c * psi n X ω) (hZnn n) P) atTop
      (𝓝 (NNExp (fun ω => c * X ω) hcXnn P)) :=
    monotone_convergence hZm hZnn hZmono hZtends hcXm hcXnn P
  have hZeq : ∀ n, NNExp (fun ω => c * psi n X ω) (hZnn n) P
      = ENNReal.ofReal c * NNExp (psi n X) (psi_nonneg n hXnn) P := by
    intro n
    rw [nnExp_of_simple ((IsSimpleRV.psi' n hXm hXnn).const_mul c) (hZnn n) P,
      simpleExp_const_mul (IsSimpleRV.psi' n hXm hXnn) c P,
      nnExp_of_simple (IsSimpleRV.psi' n hXm hXnn) (psi_nonneg n hXnn) P,
      ENNReal.ofReal_mul hc]
  simp_rw [hZeq] at hZtendsNN
  have hRHStends : Tendsto (fun n => ENNReal.ofReal c * NNExp (psi n X) (psi_nonneg n hXnn) P)
      atTop (𝓝 (ENNReal.ofReal c * NNExp X hXnn P)) :=
    ENNReal.Tendsto.const_mul hXtends (Or.inr ENNReal.ofReal_ne_top)
  exact tendsto_nhds_unique hZtendsNN hRHStends

/-- If `X ⊥ Y`, then `f(X) ⊥ g(Y)` for measurable `f, g` — the slide states this parenthetically
without proof ("Expectation and Independence" bullet), but it's immediate from the Borel-set
definition of `IndepPair`: `(f∘X)⁻¹A = X⁻¹(f⁻¹A)` and `f⁻¹A` is still measurable. -/
theorem IndepPair.comp {X Y : Ω → ℝ} {P : Measure Ω} (hindep : IndepPair P X Y) {f g : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) :
    IndepPair P (fun ω => f (X ω)) (fun ω => g (Y ω)) := by
  intro A B hA hB
  exact hindep (f ⁻¹' A) (g ⁻¹' B) (hf hA) (hg hB)

/-! **Formalization note (scope deviation):** the slide's next bullet, "Expectation and
Independence" for nonnegative RVs (`X ⊥ Y ⟹ E(XY)=E(X)E(Y)`, via `Ψₙ(X) ⊥ Ψₙ(Y)` and MCT exactly
as for `nnExp_linear` above), is *not* formalized here. The proof is mathematically the same
shape as `nnExp_linear`'s (apply MCT to `Ψₙ(X)Ψₙ(Y) → XY`, reduce to `simpleExp_indep_mul` at
each finite stage, pass to the limit), and a full Lean proof was written along exactly those
lines — but it hits a severe, reproducible Lean elaborator performance wall (timeouts past 4
million heartbeats) when unifying `simpleExp_indep_mul`'s conclusion against the `Ψₙ(X)·Ψₙ(Y)`
specialization, that several rounds of restructuring (extracting the `⨆`-commutes-with-`·` step
into its own lemma, replacing `simp_rw` with a single `rw [funext ...]`, naming every
intermediate term instead of inlining) did not resolve. Deferred for a session that can isolate
the exact pathological subterm (e.g. via `set_option diagnostics true`) rather than continuing
to spend unbounded effort working around a kernel-performance issue rather than a mathematical
gap. -/

/-! ## Countable Linearity -/

/-- `NNExp` depends only on the underlying function (proof-irrelevance congruence, matching
`simpleExp_congr`'s role for `SimpleExp`). -/
theorem nnExp_congr {X Y : Ω → ℝ} (hX : ∀ ω, 0 ≤ X ω) (hY : ∀ ω, 0 ≤ Y ω) (h : X = Y)
    (P : Measure Ω) : NNExp X hX P = NNExp Y hY P := by subst h; rfl

theorem nnExp_zero (P : Measure Ω) [IsProbabilityMeasure P] :
    NNExp (fun _ : Ω => (0 : ℝ)) (fun _ => le_refl 0) P = 0 := by
  have hfin : (Set.range (fun _ : Ω => (0 : ℝ))).Finite :=
    (Set.finite_singleton (0 : ℝ)).subset (Set.range_subset_iff.mpr (fun _ => rfl))
  have hX : IsSimpleRV (fun _ : Ω => (0 : ℝ)) := ⟨measurable_const, hfin⟩
  rw [nnExp_of_simple hX (fun _ => le_refl 0) P]
  unfold SimpleExp
  have hz : ∀ x ∈ hX.2.toFinset, x * (P ((fun _ : Ω => (0 : ℝ)) ⁻¹' {x})).toReal = 0 := by
    intro x hx
    obtain ⟨ω, hω⟩ := hX.2.mem_toFinset.mp hx
    rw [← hω]; ring
  rw [Finset.sum_congr rfl hz]
  simp

/-- `NNExp` of the `n`-th partial sum of a nonnegative sequence equals the partial sum of
`NNExp`s, via `nnExp_linear` (with `a = b = 1`) and induction. -/
theorem nnExp_partialSum {X : ℕ → Ω → ℝ} (hXm : ∀ n, Measurable (X n)) (hXnn : ∀ n ω, 0 ≤ X n ω)
    (P : Measure Ω) [IsProbabilityMeasure P] :
    ∀ n, ∀ hMnn : ∀ ω, 0 ≤ ∑ i ∈ Finset.range n, X i ω,
      NNExp (fun ω => ∑ i ∈ Finset.range n, X i ω) hMnn P
        = ∑ i ∈ Finset.range n, NNExp (X i) (hXnn i) P := by
  intro n
  induction n with
  | zero =>
    intro hMnn
    rw [nnExp_congr hMnn (fun _ => le_refl 0) (by simp) P, nnExp_zero P]
    simp
  | succ k ih =>
    intro hMnn
    have hMnn' : ∀ ω, 0 ≤ ∑ i ∈ Finset.range k, X i ω :=
      fun ω => Finset.sum_nonneg fun i _ => hXnn i ω
    have hABnn : ∀ ω, 0 ≤ 1 * (∑ i ∈ Finset.range k, X i ω) + 1 * X k ω :=
      fun ω => add_nonneg (mul_nonneg zero_le_one (hMnn' ω)) (mul_nonneg zero_le_one (hXnn k ω))
    have heq : (fun ω => ∑ i ∈ Finset.range (k + 1), X i ω)
        = (fun ω => 1 * (∑ i ∈ Finset.range k, X i ω) + 1 * X k ω) := by
      funext ω; rw [Finset.sum_range_succ]; ring
    rw [nnExp_congr hMnn hABnn heq P]
    rw [nnExp_linear (Finset.measurable_sum _ (fun i _ => hXm i)) (hXm k) hMnn' (hXnn k)
      (zero_lt_one) (zero_lt_one) P hABnn, ih hMnn']
    rw [Finset.sum_range_succ]
    simp [ENNReal.ofReal_one]

/-- **Countable Linearity** (slide): if the partial sums of a nonnegative sequence `Xₙ ≥ 0`
converge to `S`, then `E(S) = Σₙ E(Xₙ)` — matching the book's own equation chain
`E(ΣXₙ) = E(lim Mₙ) = lim E(Mₙ) = Σ E(Xₙ)` exactly, with `S` standing for `lim Mₙ = ΣXₙ`
(stated as a hypothesis rather than literally as a real-valued `tsum`, since `tsum` on `ℝ`
silently defaults to `0` for non-summable series — exactly the case the slide is most
interested in, where the total may be infinite). -/
theorem nnExp_countable_additive {X : ℕ → Ω → ℝ} (hXm : ∀ n, Measurable (X n))
    (hXnn : ∀ n ω, 0 ≤ X n ω) {S : Ω → ℝ} (hSm : Measurable S) (hSnn : ∀ ω, 0 ≤ S ω)
    (hStends : ∀ ω, Tendsto (fun n => ∑ i ∈ Finset.range n, X i ω) atTop (𝓝 (S ω)))
    (P : Measure Ω) [IsProbabilityMeasure P] :
    NNExp S hSnn P = ∑' n, NNExp (X n) (hXnn n) P := by
  have hMnn : ∀ n ω, 0 ≤ ∑ i ∈ Finset.range n, X i ω :=
    fun n ω => Finset.sum_nonneg fun i _ => hXnn i ω
  have hMm : ∀ n, Measurable (fun ω => ∑ i ∈ Finset.range n, X i ω) :=
    fun n => Finset.measurable_sum _ (fun i _ => hXm i)
  have hMmono : ∀ ω, Monotone (fun n => ∑ i ∈ Finset.range n, X i ω) := by
    intro ω n m hnm
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hnm)
      (fun i _ _ => hXnn i ω)
  have hMNNtends : Tendsto (fun n => NNExp (fun ω => ∑ i ∈ Finset.range n, X i ω) (hMnn n) P)
      atTop (𝓝 (NNExp S hSnn P)) :=
    monotone_convergence hMm (hMnn ·) hMmono hStends hSm hSnn P
  simp_rw [nnExp_partialSum hXm hXnn P] at hMNNtends
  exact tendsto_nhds_unique hMNNtends (ENNReal.summable.hasSum.tendsto_sum_nat)

/-! ## Expectations of Arbitrary Random Variables

Uses Mathlib's own `posPart`/`negPart` (notation `X⁺`/`X⁻`, pointwise on `Ω → ℝ` via the Pi
order) directly, rather than redefining them — `X⁺ - X⁻ = X`, `0 ≤ X⁺`, `0 ≤ X⁻` are already
`posPart_sub_negPart`, `posPart_nonneg`, `negPart_nonneg` in Mathlib, exactly matching the
slide's own `X⁺(ω) = max(X(ω),0)`, `X⁻(ω) = max(-X(ω),0)`, `X = X⁺ - X⁻`. -/

theorem posPart_apply (X : Ω → ℝ) (ω : Ω) : X⁺ ω = max (X ω) 0 := rfl
theorem negPart_apply (X : Ω → ℝ) (ω : Ω) : X⁻ ω = max (-X ω) 0 := rfl

theorem posPart_measurable {X : Ω → ℝ} (hX : Measurable X) : Measurable X⁺ := by
  have h : X⁺ = fun ω => max (X ω) 0 := by funext ω; exact posPart_apply X ω
  rw [h]; exact hX.max measurable_const

theorem negPart_measurable {X : Ω → ℝ} (hX : Measurable X) : Measurable X⁻ := by
  have h : X⁻ = fun ω => max (-X ω) 0 := by funext ω; exact negPart_apply X ω
  rw [h]; exact hX.neg.max measurable_const

theorem posPart_add_le (X Y : Ω → ℝ) (ω : Ω) :
    (fun ω => X ω + Y ω)⁺ ω ≤ X⁺ ω + Y⁺ ω := by
  rw [posPart_apply, posPart_apply, posPart_apply]
  rcases le_total (X ω + Y ω) 0 with h | h
  · have : (0 : ℝ) ≤ max (X ω) 0 + max (Y ω) 0 := add_nonneg (le_max_right _ _) (le_max_right _ _)
    rwa [max_eq_right h]
  · rw [max_eq_left h]
    exact add_le_add (le_max_left _ _) (le_max_left _ _)

theorem negPart_add_le (X Y : Ω → ℝ) (ω : Ω) :
    (fun ω => X ω + Y ω)⁻ ω ≤ X⁻ ω + Y⁻ ω := by
  rw [negPart_apply, negPart_apply, negPart_apply]
  rcases le_total (-(X ω + Y ω)) 0 with h | h
  · have : (0 : ℝ) ≤ max (-X ω) 0 + max (-Y ω) 0 :=
      add_nonneg (le_max_right _ _) (le_max_right _ _)
    rwa [max_eq_right h]
  · rw [max_eq_left h, show -(X ω + Y ω) = -X ω + -Y ω by ring]
    exact add_le_add (le_max_left _ _) (le_max_left _ _)

/-- **Only defined when at least one of `E(X⁺), E(X⁻)` is finite** (slide) — we take the
stronger "both finite" case (matching the book's own subsequent restriction to "random
variables with finite expectation" for every theorem it actually proves: Linearity, and —
cited without proof, as Exercises 4.3.2/4.3.4 — Order Preservation and
Independence-and-Expectation). -/
def HasFiniteExp (X : Ω → ℝ) (P : Measure Ω) : Prop :=
  NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P ≠ ∞ ∧ NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P ≠ ∞

/-- `E(X) = E(X⁺) - E(X⁻)` (slide), in the finite-expectation case. -/
noncomputable def Exp (X : Ω → ℝ) (P : Measure Ω) : ℝ :=
  (NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P).toReal
    - (NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P).toReal

/-- Finite expectation is closed under addition, via `(X+Y)± ≤ X± + Y±` and `nnExp_linear`. -/
theorem HasFiniteExp.add {X Y : Ω → ℝ} (hXm : Measurable X) (hYm : Measurable Y) (P : Measure Ω)
    [IsProbabilityMeasure P] (hXfin : HasFiniteExp X P) (hYfin : HasFiniteExp Y P) :
    HasFiniteExp (fun ω => X ω + Y ω) P := by
  have hb1 : NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P
      + NNExp Y⁺ (fun ω => posPart_nonneg (Y ω)) P ≠ ∞ :=
    ENNReal.add_ne_top.mpr ⟨hXfin.1, hYfin.1⟩
  have hb2 : NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P
      + NNExp Y⁻ (fun ω => negPart_nonneg (Y ω)) P ≠ ∞ :=
    ENNReal.add_ne_top.mpr ⟨hXfin.2, hYfin.2⟩
  have heq1 : NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P
      + NNExp Y⁺ (fun ω => posPart_nonneg (Y ω)) P
      = NNExp (fun ω => X⁺ ω + Y⁺ ω)
        (fun ω => add_nonneg (posPart_nonneg (X ω)) (posPart_nonneg (Y ω))) P := by
    have hnn : ∀ ω, 0 ≤ 1 * X⁺ ω + 1 * Y⁺ ω := fun ω => by
      rw [one_mul, one_mul]; exact add_nonneg (posPart_nonneg (X ω)) (posPart_nonneg (Y ω))
    have h := nnExp_linear (posPart_measurable hXm) (posPart_measurable hYm)
      (fun ω => posPart_nonneg (X ω)) (fun ω => posPart_nonneg (Y ω)) zero_lt_one zero_lt_one P
      hnn
    simpa only [ENNReal.ofReal_one, one_mul] using h.symm
  have heq2 : NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P
      + NNExp Y⁻ (fun ω => negPart_nonneg (Y ω)) P
      = NNExp (fun ω => X⁻ ω + Y⁻ ω)
        (fun ω => add_nonneg (negPart_nonneg (X ω)) (negPart_nonneg (Y ω))) P := by
    have hnn : ∀ ω, 0 ≤ 1 * X⁻ ω + 1 * Y⁻ ω := fun ω => by
      rw [one_mul, one_mul]; exact add_nonneg (negPart_nonneg (X ω)) (negPart_nonneg (Y ω))
    have h := nnExp_linear (negPart_measurable hXm) (negPart_measurable hYm)
      (fun ω => negPart_nonneg (X ω)) (fun ω => negPart_nonneg (Y ω)) zero_lt_one zero_lt_one P
      hnn
    simpa only [ENNReal.ofReal_one, one_mul] using h.symm
  refine ⟨ne_top_of_le_ne_top (heq1 ▸ hb1) ?_, ne_top_of_le_ne_top (heq2 ▸ hb2) ?_⟩
  · exact nnExp_mono (fun ω => posPart_nonneg ((fun ω => X ω + Y ω) ω)) _
      (posPart_add_le X Y) P
  · exact nnExp_mono (fun ω => negPart_nonneg ((fun ω => X ω + Y ω) ω)) _
      (negPart_add_le X Y) P

/-- **Linearity** for arbitrary RVs with finite expectation (slide "Properties of Expectation:
Finite Linearity"), via the book's own rearrangement trick:
`(X+Y)⁺+X⁻+Y⁻ = (X+Y)⁻+X⁺+Y⁺` (both sides equal `X+Y+X⁻+Y⁻` after substituting
`X⁺=X+X⁻`, `Y⁺=Y+Y⁻`, `(X+Y)⁺=(X+Y)+(X+Y)⁻`), so applying (finite, nonnegative) `NNExp` to
both sides and using `nnExp_linear` twice per side gives the slide's displayed equation
directly. -/
theorem exp_add {X Y : Ω → ℝ} (hXm : Measurable X) (hYm : Measurable Y) (P : Measure Ω)
    [IsProbabilityMeasure P] (hXfin : HasFiniteExp X P) (hYfin : HasFiniteExp Y P) :
    Exp (fun ω => X ω + Y ω) P = Exp X P + Exp Y P := by
  have hXYm : Measurable (fun ω => X ω + Y ω) := hXm.add hYm
  have hpXY : ∀ ω, 0 ≤ (fun ω => X ω + Y ω)⁺ ω := fun ω => posPart_nonneg _
  have hnXY : ∀ ω, 0 ≤ (fun ω => X ω + Y ω)⁻ ω := fun ω => negPart_nonneg _
  -- the pointwise rearrangement identity
  have hptwise : ∀ ω, (fun ω => X ω + Y ω)⁺ ω + X⁻ ω + Y⁻ ω
      = (fun ω => X ω + Y ω)⁻ ω + X⁺ ω + Y⁺ ω := by
    intro ω
    show (X ω + Y ω)⁺ + (X ω)⁻ + (Y ω)⁻ = (X ω + Y ω)⁻ + (X ω)⁺ + (Y ω)⁺
    have e1 := posPart_sub_negPart (X ω + Y ω)
    have e2 := posPart_sub_negPart (X ω)
    have e3 := posPart_sub_negPart (Y ω)
    linarith
  have hfuneq : (fun ω => (fun ω => X ω + Y ω)⁺ ω + X⁻ ω + Y⁻ ω)
      = (fun ω => (fun ω => X ω + Y ω)⁻ ω + X⁺ ω + Y⁺ ω) := funext hptwise
  -- `NNExp` of the three-term sums, via two applications of `nnExp_linear` each
  have hL1 : NNExp (fun ω => (fun ω => X ω + Y ω)⁺ ω + X⁻ ω) (fun ω => add_nonneg (hpXY ω)
      (negPart_nonneg (X ω))) P = NNExp (fun ω => X ω + Y ω)⁺ hpXY P
        + NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P := by
    have h := nnExp_linear (posPart_measurable hXYm) (negPart_measurable hXm) hpXY
      (fun ω => negPart_nonneg (X ω)) zero_lt_one zero_lt_one P
      (fun ω => by rw [one_mul, one_mul]; exact add_nonneg (hpXY ω) (negPart_nonneg (X ω)))
    simpa only [ENNReal.ofReal_one, one_mul] using h
  have hL2 : NNExp (fun ω => (fun ω => X ω + Y ω)⁺ ω + X⁻ ω + Y⁻ ω)
      (fun ω => add_nonneg (add_nonneg (hpXY ω) (negPart_nonneg (X ω))) (negPart_nonneg (Y ω)))
      P = NNExp (fun ω => (fun ω => X ω + Y ω)⁺ ω + X⁻ ω) (fun ω => add_nonneg (hpXY ω)
        (negPart_nonneg (X ω))) P + NNExp Y⁻ (fun ω => negPart_nonneg (Y ω)) P := by
    have hnn : ∀ ω, 0 ≤ 1 * ((fun ω => X ω + Y ω)⁺ ω + X⁻ ω) + 1 * Y⁻ ω := fun ω => by
      rw [one_mul, one_mul]
      exact add_nonneg (add_nonneg (hpXY ω) (negPart_nonneg (X ω))) (negPart_nonneg (Y ω))
    have h := nnExp_linear ((posPart_measurable hXYm).add (negPart_measurable hXm))
      (negPart_measurable hYm) (fun ω => add_nonneg (hpXY ω) (negPart_nonneg (X ω)))
      (fun ω => negPart_nonneg (Y ω)) zero_lt_one zero_lt_one P hnn
    simp only [show (fun ω => X ω + Y ω)⁺ + X⁻ = fun ω => (fun ω => X ω + Y ω)⁺ ω + X⁻ ω from
      funext fun ω => rfl] at h
    simpa only [ENNReal.ofReal_one, one_mul] using h
  have hR1 : NNExp (fun ω => (fun ω => X ω + Y ω)⁻ ω + X⁺ ω) (fun ω => add_nonneg (hnXY ω)
      (posPart_nonneg (X ω))) P = NNExp (fun ω => X ω + Y ω)⁻ hnXY P
        + NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P := by
    have h := nnExp_linear (negPart_measurable hXYm) (posPart_measurable hXm) hnXY
      (fun ω => posPart_nonneg (X ω)) zero_lt_one zero_lt_one P
      (fun ω => by rw [one_mul, one_mul]; exact add_nonneg (hnXY ω) (posPart_nonneg (X ω)))
    simpa only [ENNReal.ofReal_one, one_mul] using h
  have hR2 : NNExp (fun ω => (fun ω => X ω + Y ω)⁻ ω + X⁺ ω + Y⁺ ω)
      (fun ω => add_nonneg (add_nonneg (hnXY ω) (posPart_nonneg (X ω))) (posPart_nonneg (Y ω)))
      P = NNExp (fun ω => (fun ω => X ω + Y ω)⁻ ω + X⁺ ω) (fun ω => add_nonneg (hnXY ω)
        (posPart_nonneg (X ω))) P + NNExp Y⁺ (fun ω => posPart_nonneg (Y ω)) P := by
    have hnn : ∀ ω, 0 ≤ 1 * ((fun ω => X ω + Y ω)⁻ ω + X⁺ ω) + 1 * Y⁺ ω := fun ω => by
      rw [one_mul, one_mul]
      exact add_nonneg (add_nonneg (hnXY ω) (posPart_nonneg (X ω))) (posPart_nonneg (Y ω))
    have h := nnExp_linear ((negPart_measurable hXYm).add (posPart_measurable hXm))
      (posPart_measurable hYm) (fun ω => add_nonneg (hnXY ω) (posPart_nonneg (X ω)))
      (fun ω => posPart_nonneg (Y ω)) zero_lt_one zero_lt_one P hnn
    simp only [show (fun ω => X ω + Y ω)⁻ + X⁺ = fun ω => (fun ω => X ω + Y ω)⁻ ω + X⁺ ω from
      funext fun ω => rfl] at h
    simpa only [ENNReal.ofReal_one, one_mul] using h
  have hcongr := nnExp_congr
    (fun ω => add_nonneg (add_nonneg (hpXY ω) (negPart_nonneg (X ω))) (negPart_nonneg (Y ω)))
    (fun ω => add_nonneg (add_nonneg (hnXY ω) (posPart_nonneg (X ω))) (posPart_nonneg (Y ω)))
    hfuneq P
  have hcombine : NNExp (fun ω => X ω + Y ω)⁺ hpXY P + NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P
      + NNExp Y⁻ (fun ω => negPart_nonneg (Y ω)) P
      = NNExp (fun ω => X ω + Y ω)⁻ hnXY P + NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P
        + NNExp Y⁺ (fun ω => posPart_nonneg (Y ω)) P :=
    calc NNExp (fun ω => X ω + Y ω)⁺ hpXY P + NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P
          + NNExp Y⁻ (fun ω => negPart_nonneg (Y ω)) P
        = NNExp (fun ω => (fun ω => X ω + Y ω)⁺ ω + X⁻ ω) (fun ω => add_nonneg (hpXY ω)
            (negPart_nonneg (X ω))) P + NNExp Y⁻ (fun ω => negPart_nonneg (Y ω)) P := by
          rw [← hL1]
      _ = NNExp (fun ω => (fun ω => X ω + Y ω)⁺ ω + X⁻ ω + Y⁻ ω)
          (fun ω => add_nonneg (add_nonneg (hpXY ω) (negPart_nonneg (X ω)))
            (negPart_nonneg (Y ω))) P := by rw [← hL2]
      _ = NNExp (fun ω => (fun ω => X ω + Y ω)⁻ ω + X⁺ ω + Y⁺ ω)
          (fun ω => add_nonneg (add_nonneg (hnXY ω) (posPart_nonneg (X ω)))
            (posPart_nonneg (Y ω))) P := hcongr
      _ = NNExp (fun ω => (fun ω => X ω + Y ω)⁻ ω + X⁺ ω) (fun ω => add_nonneg (hnXY ω)
          (posPart_nonneg (X ω))) P + NNExp Y⁺ (fun ω => posPart_nonneg (Y ω)) P := hR2
      _ = NNExp (fun ω => X ω + Y ω)⁻ hnXY P + NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P
          + NNExp Y⁺ (fun ω => posPart_nonneg (Y ω)) P := by rw [hR1]
  -- `hcombine : NNExp(X+Y)⁺ + NNExp X⁻ + NNExp Y⁻ = NNExp(X+Y)⁻ + NNExp X⁺ + NNExp Y⁺`
  have hXYfin : HasFiniteExp (fun ω => X ω + Y ω) P := hXfin.add hXm hYm P hYfin
  have hne1 : NNExp (fun ω => X ω + Y ω)⁺ hpXY P ≠ ∞ := hXYfin.1
  have hne2 : NNExp (fun ω => X ω + Y ω)⁻ hnXY P ≠ ∞ := hXYfin.2
  have hne3 : NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P ≠ ∞ := hXfin.1
  have hne4 : NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P ≠ ∞ := hXfin.2
  have hne5 : NNExp Y⁺ (fun ω => posPart_nonneg (Y ω)) P ≠ ∞ := hYfin.1
  have hne6 : NNExp Y⁻ (fun ω => negPart_nonneg (Y ω)) P ≠ ∞ := hYfin.2
  unfold Exp
  have hreal : (NNExp (fun ω => X ω + Y ω)⁺ hpXY P).toReal
        + (NNExp X⁻ (fun ω => negPart_nonneg (X ω)) P).toReal
        + (NNExp Y⁻ (fun ω => negPart_nonneg (Y ω)) P).toReal
      = (NNExp (fun ω => X ω + Y ω)⁻ hnXY P).toReal
        + (NNExp X⁺ (fun ω => posPart_nonneg (X ω)) P).toReal
        + (NNExp Y⁺ (fun ω => posPart_nonneg (Y ω)) P).toReal := by
    have := congrArg ENNReal.toReal hcombine
    rwa [ENNReal.toReal_add (ENNReal.add_ne_top.mpr ⟨hne1, hne4⟩) hne6,
      ENNReal.toReal_add hne1 hne4,
      ENNReal.toReal_add (ENNReal.add_ne_top.mpr ⟨hne2, hne3⟩) hne5,
      ENNReal.toReal_add hne2 hne3] at this
  linarith


/-! ## Scalar Multiplication (the other half of "Properties of Expectation: Linearity") -/

/-- `(c•X)⁺ = c•X⁺` pointwise when `c ≥ 0`: scaling by a nonnegative constant is monotone, and
any monotone map of a linear order preserves `max` (`Monotone.map_max`). -/
theorem posPart_const_mul_nonneg {c : ℝ} (hc : 0 ≤ c) (X : Ω → ℝ) (ω : Ω) :
    (fun ω => c * X ω)⁺ ω = c * X⁺ ω := by
  have hmono : Monotone (fun x : ℝ => c * x) := fun a b hab => mul_le_mul_of_nonneg_left hab hc
  have h : (fun x : ℝ => c * x) (max (X ω) 0)
      = max ((fun x : ℝ => c * x) (X ω)) ((fun x : ℝ => c * x) 0) := hmono.map_max
  simp only [mul_zero] at h
  rw [posPart_apply, posPart_apply]
  exact h.symm

/-- `(c•X)⁻ = c•X⁻` pointwise when `c ≥ 0`. -/
theorem negPart_const_mul_nonneg {c : ℝ} (hc : 0 ≤ c) (X : Ω → ℝ) (ω : Ω) :
    (fun ω => c * X ω)⁻ ω = c * X⁻ ω := by
  have hmono : Monotone (fun x : ℝ => c * x) := fun a b hab => mul_le_mul_of_nonneg_left hab hc
  have h : (fun x : ℝ => c * x) (max (-X ω) 0)
      = max ((fun x : ℝ => c * x) (-X ω)) ((fun x : ℝ => c * x) 0) := hmono.map_max
  simp only [mul_zero] at h
  rw [negPart_apply, negPart_apply, show -(c * X ω) = c * (-X ω) by ring]
  exact h.symm

/-- `(c•X)⁺ = (-c)•X⁻` pointwise when `c ≤ 0` (scaling by a negative constant flips which part
is which) — reduces to the `c ≥ 0` case of `Monotone.map_max` via `d := -c ≥ 0`. -/
theorem posPart_const_mul_nonpos {c : ℝ} (hc : c ≤ 0) (X : Ω → ℝ) (ω : Ω) :
    (fun ω => c * X ω)⁺ ω = (-c) * X⁻ ω := by
  have hd : 0 ≤ -c := neg_nonneg.mpr hc
  have hmono : Monotone (fun x : ℝ => (-c) * x) := fun a b hab => mul_le_mul_of_nonneg_left hab hd
  have h : (fun x : ℝ => (-c) * x) (max (-X ω) 0)
      = max ((fun x : ℝ => (-c) * x) (-X ω)) ((fun x : ℝ => (-c) * x) 0) := hmono.map_max
  simp only [mul_zero] at h
  rw [posPart_apply, negPart_apply, show c * X ω = (-c) * (-X ω) by ring]
  exact h.symm

/-- `(c•X)⁻ = (-c)•X⁺` pointwise when `c ≤ 0`. -/
theorem negPart_const_mul_nonpos {c : ℝ} (hc : c ≤ 0) (X : Ω → ℝ) (ω : Ω) :
    (fun ω => c * X ω)⁻ ω = (-c) * X⁺ ω := by
  have hd : 0 ≤ -c := neg_nonneg.mpr hc
  have hmono : Monotone (fun x : ℝ => (-c) * x) := fun a b hab => mul_le_mul_of_nonneg_left hab hd
  have h : (fun x : ℝ => (-c) * x) (max (X ω) 0)
      = max ((fun x : ℝ => (-c) * x) (X ω)) ((fun x : ℝ => (-c) * x) 0) := hmono.map_max
  simp only [mul_zero] at h
  rw [negPart_apply, posPart_apply, show -(c * X ω) = (-c) * X ω by ring]
  exact h.symm

/-- Finite expectation is closed under scalar multiplication. Each nonnegativity witness passed
to `nnExp_congr` is given an explicit `have`-ascribed type (rather than inlined as an anonymous
term) so that the *bundled* shape `(fun ω => c * X ω)⁺` — the one `HasFiniteExp`'s own
definition actually produces — is pinned down before elaborating the proof term; leaving it
implicit lets Lean's elaborator pick the defeq-but-syntactically-different pointwise shape
`fun ω => (c * X ω)⁺`, which then makes the following `rw` fail to find its pattern. -/
theorem HasFiniteExp.const_mul {X : Ω → ℝ} (hXm : Measurable X) (P : Measure Ω)
    [IsProbabilityMeasure P] (hXfin : HasFiniteExp X P) (c : ℝ) :
    HasFiniteExp (fun ω => c * X ω) P := by
  rcases le_total 0 c with hc | hc
  · have heqp : (fun ω => c * X ω)⁺ = fun ω => c * X⁺ ω := funext (posPart_const_mul_nonneg hc X)
    have heqn : (fun ω => c * X ω)⁻ = fun ω => c * X⁻ ω := funext (negPart_const_mul_nonneg hc X)
    have hp1 : ∀ ω, 0 ≤ (fun ω => c * X ω)⁺ ω := fun ω => posPart_nonneg _
    have hp2 : ∀ ω, 0 ≤ (fun ω : Ω => c * X⁺ ω) ω := fun ω => mul_nonneg hc (posPart_nonneg (X ω))
    have hn1 : ∀ ω, 0 ≤ (fun ω => c * X ω)⁻ ω := fun ω => negPart_nonneg _
    have hn2 : ∀ ω, 0 ≤ (fun ω : Ω => c * X⁻ ω) ω := fun ω => mul_nonneg hc (negPart_nonneg (X ω))
    refine ⟨?_, ?_⟩
    · rw [nnExp_congr hp1 hp2 heqp P,
        nnExp_const_mul (posPart_measurable hXm) (fun ω => posPart_nonneg (X ω)) hc P hp2]
      exact ENNReal.mul_ne_top ENNReal.ofReal_ne_top hXfin.1
    · rw [nnExp_congr hn1 hn2 heqn P,
        nnExp_const_mul (negPart_measurable hXm) (fun ω => negPart_nonneg (X ω)) hc P hn2]
      exact ENNReal.mul_ne_top ENNReal.ofReal_ne_top hXfin.2
  · have hc' : 0 ≤ -c := neg_nonneg.mpr hc
    have heqp : (fun ω => c * X ω)⁺ = fun ω => (-c) * X⁻ ω :=
      funext (posPart_const_mul_nonpos hc X)
    have heqn : (fun ω => c * X ω)⁻ = fun ω => (-c) * X⁺ ω :=
      funext (negPart_const_mul_nonpos hc X)
    have hp1 : ∀ ω, 0 ≤ (fun ω => c * X ω)⁺ ω := fun ω => posPart_nonneg _
    have hp2 : ∀ ω, 0 ≤ (fun ω : Ω => (-c) * X⁻ ω) ω :=
      fun ω => mul_nonneg hc' (negPart_nonneg (X ω))
    have hn1 : ∀ ω, 0 ≤ (fun ω => c * X ω)⁻ ω := fun ω => negPart_nonneg _
    have hn2 : ∀ ω, 0 ≤ (fun ω : Ω => (-c) * X⁺ ω) ω :=
      fun ω => mul_nonneg hc' (posPart_nonneg (X ω))
    refine ⟨?_, ?_⟩
    · rw [nnExp_congr hp1 hp2 heqp P,
        nnExp_const_mul (negPart_measurable hXm) (fun ω => negPart_nonneg (X ω)) hc' P hp2]
      exact ENNReal.mul_ne_top ENNReal.ofReal_ne_top hXfin.2
    · rw [nnExp_congr hn1 hn2 heqn P,
        nnExp_const_mul (posPart_measurable hXm) (fun ω => posPart_nonneg (X ω)) hc' P hn2]
      exact ENNReal.mul_ne_top ENNReal.ofReal_ne_top hXfin.1

/-- **Scalar multiplication** for arbitrary RVs with finite expectation (the other half of the
slide's "Properties of Expectation: Linearity"), via the same pointwise `(c•X)±` identities as
`HasFiniteExp.const_mul` above. -/
theorem exp_const_mul {X : Ω → ℝ} (hXm : Measurable X) (P : Measure Ω) [IsProbabilityMeasure P]
    (hXfin : HasFiniteExp X P) (c : ℝ) :
    Exp (fun ω => c * X ω) P = c * Exp X P := by
  unfold Exp
  rcases le_total 0 c with hc | hc
  · have heqp : (fun ω => c * X ω)⁺ = fun ω => c * X⁺ ω := funext (posPart_const_mul_nonneg hc X)
    have heqn : (fun ω => c * X ω)⁻ = fun ω => c * X⁻ ω := funext (negPart_const_mul_nonneg hc X)
    have hp1 : ∀ ω, 0 ≤ (fun ω => c * X ω)⁺ ω := fun ω => posPart_nonneg _
    have hp2 : ∀ ω, 0 ≤ (fun ω : Ω => c * X⁺ ω) ω := fun ω => mul_nonneg hc (posPart_nonneg (X ω))
    have hn1 : ∀ ω, 0 ≤ (fun ω => c * X ω)⁻ ω := fun ω => negPart_nonneg _
    have hn2 : ∀ ω, 0 ≤ (fun ω : Ω => c * X⁻ ω) ω := fun ω => mul_nonneg hc (negPart_nonneg (X ω))
    rw [nnExp_congr hp1 hp2 heqp P, nnExp_congr hn1 hn2 heqn P,
      nnExp_const_mul (posPart_measurable hXm) (fun ω => posPart_nonneg (X ω)) hc P hp2,
      nnExp_const_mul (negPart_measurable hXm) (fun ω => negPart_nonneg (X ω)) hc P hn2,
      ENNReal.toReal_mul, ENNReal.toReal_mul, ENNReal.toReal_ofReal hc]
    ring
  · have hc' : 0 ≤ -c := neg_nonneg.mpr hc
    have heqp : (fun ω => c * X ω)⁺ = fun ω => (-c) * X⁻ ω :=
      funext (posPart_const_mul_nonpos hc X)
    have heqn : (fun ω => c * X ω)⁻ = fun ω => (-c) * X⁺ ω :=
      funext (negPart_const_mul_nonpos hc X)
    have hp1 : ∀ ω, 0 ≤ (fun ω => c * X ω)⁺ ω := fun ω => posPart_nonneg _
    have hp2 : ∀ ω, 0 ≤ (fun ω : Ω => (-c) * X⁻ ω) ω :=
      fun ω => mul_nonneg hc' (negPart_nonneg (X ω))
    have hn1 : ∀ ω, 0 ≤ (fun ω => c * X ω)⁻ ω := fun ω => negPart_nonneg _
    have hn2 : ∀ ω, 0 ≤ (fun ω : Ω => (-c) * X⁺ ω) ω :=
      fun ω => mul_nonneg hc' (posPart_nonneg (X ω))
    rw [nnExp_congr hp1 hp2 heqp P, nnExp_congr hn1 hn2 heqn P,
      nnExp_const_mul (negPart_measurable hXm) (fun ω => negPart_nonneg (X ω)) hc' P hp2,
      nnExp_const_mul (posPart_measurable hXm) (fun ω => posPart_nonneg (X ω)) hc' P hn2,
      ENNReal.toReal_mul, ENNReal.toReal_mul, ENNReal.toReal_ofReal hc']
    ring
