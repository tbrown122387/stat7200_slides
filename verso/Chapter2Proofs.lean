import Mathlib.Tactic
import Mathlib.MeasureTheory.OuterMeasure.Induced
import Mathlib.MeasureTheory.SetSemiring
import Mathlib.MeasureTheory.Measure.Typeclasses.Probability
import Mathlib.Topology.UnitInterval

open MeasureTheory Set
open scoped ENNReal

variable {Ω : Type*}

/-- **Semialgebra** (slide "Semialgebra"): `IsSetSemiring` is Mathlib's semiring-of-sets
notion (contains `∅`, closed under finite intersection, and `s \ t` is a finite disjoint
union of members) — exactly conditions (b) and (c) from the slide. We add condition (a),
that the whole space is also a member. -/
structure IsSemialgebra (J : Set (Set Ω)) : Prop extends IsSetSemiring J where
  univ_mem : (Set.univ : Set Ω) ∈ J

/-- The hypotheses (a)-(c) of the Extension Theorem. -/
structure ExtensionHyps (J : Set (Set Ω)) (P : Set Ω → ℝ≥0∞) : Prop where
  semialgebra : IsSemialgebra J
  P_empty : P ∅ = 0
  P_univ : P Set.univ = 1
  /-- (b) finite superadditivity, stated for an arbitrary finitely-indexed family of sets
  (the family function need not be injective — e.g. `fun S => B ∩ S` applied to a `Finset`
  of possibly-overlapping-after-intersection sets, as used in
  "$\mathcal{J}\subseteq\mathcal{M}$"'s argument). -/
  finite_superadd : ∀ (s : Finset (Set Ω)) (A : Set Ω → Set Ω), (∀ i ∈ s, A i ∈ J) →
      (⋃ i ∈ s, A i) ∈ J → (↑s : Set (Set Ω)).PairwiseDisjoint A →
      ∑ i ∈ s, P (A i) ≤ P (⋃ i ∈ s, A i)
  /-- (c) countable monotonicity -/
  countable_monotone : ∀ (A : Set Ω) (B : ℕ → Set Ω), A ∈ J → (∀ i, B i ∈ J) →
      A ⊆ ⋃ i, B i → P A ≤ ∑' i, P (B i)

variable {J : Set (Set Ω)} {P : Set Ω → ℝ≥0∞}

/-- The outer measure $\mathbf{P}^*$ from the slide, built via Mathlib's generic
`inducedOuterMeasure` (an arbitrary function `m` on a predicate-selected domain `P`,
extended to be `∞` outside the domain, then `OuterMeasure.ofFunction`-ed). -/
noncomputable def PStar (h : ExtensionHyps J P) : OuterMeasure Ω :=
  inducedOuterMeasure (m := fun s (_ : s ∈ J) => P s)
    h.semialgebra.toIsSetSemiring.empty_mem h.P_empty

/-- $\mathbf{P}^*(A) = \inf_{A_1,A_2,\ldots \in \mathcal{J}, A \subseteq \bigcup_i A_i} \sum_i \mathbf{P}(A_i)$
— the slide's defining formula for the outer measure (Lemma, "Outer Measure $\BP^*$"). -/
theorem PStar_eq_iInf (h : ExtensionHyps J P) (s : Set Ω) :
    PStar h s = ⨅ (t : ℕ → Set Ω) (_ : ∀ i, t i ∈ J) (_ : s ⊆ ⋃ i, t i), ∑' i, P (t i) := by
  unfold PStar inducedOuterMeasure
  simp only [OuterMeasure.ofFunction_eq_iInf_mem _ _ (P := fun s => s ∈ J)
    (fun s hs => extend_eq_top _ hs)]
  refine iInf_congr fun t => iInf_congr fun ht => iInf_congr fun _ => ?_
  exact tsum_congr fun i => extend_eq _ (ht i)

/-- **Lemma, "Outer Measure $\BP^*$" (a)**: $\mathbf{P}^*(\emptyset) = 0$. -/
theorem PStar_empty (h : ExtensionHyps J P) : PStar h ∅ = 0 := (PStar h).empty

/-- **Lemma, "Outer Measure $\BP^*$" (b)**: monotonicity. -/
theorem PStar_mono (h : ExtensionHyps J P) {A B : Set Ω} (hAB : A ⊆ B) :
    PStar h A ≤ PStar h B := (PStar h).mono hAB

/-- **Lemma, "Outer Measure $\BP^*$" (c)**: $\mathbf{P}^*$ is an extension of $\mathbf{P}$. -/
theorem PStar_eq_of_mem (h : ExtensionHyps J P) {A : Set Ω} (hA : A ∈ J) :
    PStar h A = P A := by
  apply le_antisymm
  · rw [PStar_eq_iInf]
    set t : ℕ → Set Ω := fun i => if i = 0 then A else ∅ with ht_def
    have htJ : ∀ i, t i ∈ J := fun i => by
      by_cases hi : i = 0 <;> simp [t, hi, hA, h.semialgebra.toIsSetSemiring.empty_mem]
    have hcov : A ⊆ ⋃ i, t i := subset_iUnion_of_subset 0 (by simp [t])
    refine iInf_le_of_le t (iInf_le_of_le htJ (iInf_le_of_le hcov ?_))
    rw [tsum_eq_single 0 (fun i hi => by simp [t, hi, h.P_empty])]
    simp [t]
  · rw [PStar_eq_iInf]
    refine le_iInf fun t => le_iInf fun ht => le_iInf fun hcov => ?_
    exact h.countable_monotone A t hA ht hcov

/-- **Lemma 2.3.6**: outer measure is countably subadditive (no disjointness needed —
this is `measure_iUnion_le`, derived in Mathlib from the bundled disjoint case by the
standard "disjointify" argument). -/
theorem PStar_iUnion_le (h : ExtensionHyps J P) (B : ℕ → Set Ω) :
    PStar h (⋃ n, B n) ≤ ∑' n, PStar h (B n) :=
  measure_iUnion_le B

/-- The collection $\mathcal{M}$ of $\mathbf{P}^*$-Carathéodory-measurable sets. -/
noncomputable def M (h : ExtensionHyps J P) : MeasurableSpace Ω :=
  (PStar h).caratheodory

/-- **Lemma, "$\mathcal{M}$: The Measurable Sets" (a)**: $\emptyset, \Omega \in \mathcal{M}$. -/
theorem M_empty_mem (h : ExtensionHyps J P) : MeasurableSet[M h] (∅ : Set Ω) :=
  @MeasurableSet.empty Ω (M h)

theorem M_univ_mem (h : ExtensionHyps J P) : MeasurableSet[M h] (Set.univ : Set Ω) :=
  @MeasurableSet.univ Ω (M h)

/-- **Lemma, "$\mathcal{M}$: The Measurable Sets" (b)**: closed under complement. -/
theorem M_compl (h : ExtensionHyps J P) {A : Set Ω} (hA : MeasurableSet[M h] A) :
    MeasurableSet[M h] Aᶜ :=
  hA.compl

/-- **Lemma 2.3.10**: $\mathcal{M}$ is closed under finite intersections and unions. -/
theorem M_inter (h : ExtensionHyps J P) {A B : Set Ω}
    (hA : MeasurableSet[M h] A) (hB : MeasurableSet[M h] B) : MeasurableSet[M h] (A ∩ B) :=
  hA.inter hB

theorem M_union (h : ExtensionHyps J P) {A B : Set Ω}
    (hA : MeasurableSet[M h] A) (hB : MeasurableSet[M h] B) : MeasurableSet[M h] (A ∪ B) :=
  hA.union hB

/-- **Lemma 2.3.9 / 2.3.11 / 2.3.13**: for pairwise disjoint $A_1, A_2, \ldots \in \mathcal{M}$,
$\mathbf{P}^*(\bigcup_n A_n) = \sum_n \mathbf{P}^*(A_n)$, and $\bigcup_n A_n \in \mathcal{M}$. -/
theorem PStar_iUnion_of_disjoint (h : ExtensionHyps J P) {A : ℕ → Set Ω}
    (hA : ∀ n, MeasurableSet[M h] (A n)) (hd : Pairwise (Function.onFun Disjoint A)) :
    PStar h (⋃ n, A n) = ∑' n, PStar h (A n) :=
  (PStar h).iUnion_eq_of_caratheodory hA hd

theorem M_iUnion_of_disjoint (h : ExtensionHyps J P) {A : ℕ → Set Ω}
    (hA : ∀ n, MeasurableSet[M h] (A n)) (hd : Pairwise (Function.onFun Disjoint A)) :
    MeasurableSet[M h] (⋃ n, A n) :=
  (PStar h).isCaratheodory_iUnion_of_disjoint hA hd

/-- Finite intersections of complements of $\mathcal{M}$-sets are in $\mathcal{M}$ (by
induction from pairwise intersection/complement, matching the shape produced by Mathlib's
`disjointed_eq_inter_compl`: $\bigcap_{i<n} A_i^c$). -/
theorem M_biInter_lt (h : ExtensionHyps J P) {A : ℕ → Set Ω}
    (hA : ∀ n, MeasurableSet[M h] (A n)) (n : ℕ) :
    MeasurableSet[M h] (⋂ i < n, (A i)ᶜ) := by
  induction n with
  | zero => simp [M_univ_mem h]
  | succ k ih =>
    have heq : (⋂ i < k + 1, (A i)ᶜ) = (⋂ i < k, (A i)ᶜ) ∩ (A k)ᶜ := by
      ext x
      simp only [mem_iInter, mem_compl_iff, mem_inter_iff]
      constructor
      · intro hx
        exact ⟨fun i hi => hx i (hi.trans (Nat.lt_succ_self k)), hx k (Nat.lt_succ_self k)⟩
      · rintro ⟨hx, hxk⟩ i hi
        rcases Nat.lt_succ_iff_lt_or_eq.mp hi with hi' | hi'
        · exact hx i hi'
        · exact hi' ▸ hxk
    rw [heq]
    exact M_inter h ih (M_compl h (hA k))

/-- **Lemma 2.3.14**: $\mathcal{M}$ is a $\sigma$-algebra. The only remaining content (we
already have closure under complement and finite unions/intersections) is closure under
*countable*, *not-necessarily-disjoint* unions, by disjointifying exactly as the slide does:
$B_n := A_n \cap (\bigcup_{i<n} A_i)^c = A_n \cap \bigcap_{i<n} A_i^c$. -/
theorem M_iUnion (h : ExtensionHyps J P) {A : ℕ → Set Ω} (hA : ∀ n, MeasurableSet[M h] (A n)) :
    MeasurableSet[M h] (⋃ n, A n) := by
  rw [← iUnion_disjointed]
  refine M_iUnion_of_disjoint h (fun n => ?_) (disjoint_disjointed A)
  rw [disjointed_eq_inter_compl]
  exact M_inter h (hA n) (M_biInter_lt h hA n)

/-- Given $\varepsilon>0$, there is a countable cover of `E` by sets in $\mathcal{J}$ whose
total $\mathbf{P}$-content is within $\varepsilon$ of $\mathbf{P}^*(E)$ — the approximation
step used repeatedly in "$\mathcal{J}\subseteq\mathcal{M}$". -/
theorem PStar_exists_cover (h : ExtensionHyps J P) (E : Set Ω) (hfin : PStar h E ≠ ∞)
    {ε : ℝ≥0∞} (hε : ε ≠ 0) :
    ∃ B : ℕ → Set Ω, (∀ i, B i ∈ J) ∧ E ⊆ ⋃ i, B i ∧ ∑' i, P (B i) < PStar h E + ε := by
  have hlt : PStar h E < PStar h E + ε := ENNReal.lt_add_right hfin hε
  conv at hlt => lhs; rw [PStar_eq_iInf]
  simp only [iInf_lt_iff] at hlt
  obtain ⟨B, hBJ, hBcov, hBsum⟩ := hlt
  exact ⟨B, hBJ, hBcov, hBsum⟩

/-- **$\mathcal{J} \subseteq \mathcal{M}$.** The slide's $\varepsilon$-covering argument. -/
theorem J_subset_M (h : ExtensionHyps J P) {A : Set Ω} (hA : A ∈ J) :
    MeasurableSet[M h] A := by
  rcases eq_or_ne A ∅ with rfl | hAne
  · exact M_empty_mem h
  rw [show M h = (PStar h).caratheodory from rfl, (PStar h).isCaratheodory_iff_le]
  intro E
  apply ENNReal.le_of_forall_pos_le_add
  intro ε hε hEfin
  -- (3) cover `E` by `B : ℕ → Set Ω` from `J` with total content within `ε` of `PStar h E`
  obtain ⟨B, hBJ, hBcov, hBsum⟩ :=
    PStar_exists_cover h E hEfin.ne (ε := (ε : ℝ≥0∞)) (by exact_mod_cast hε.ne')
  -- `Aᶜ` is a finite disjoint union of members of `J` (semialgebra property)
  obtain ⟨I, hI_sub, hI_disj, hI_eq⟩ :=
    h.semialgebra.toIsSetSemiring.sdiff_eq_sUnion' Set.univ h.semialgebra.univ_mem A hA
  have hAc_eq : Aᶜ = ⋃₀ (↑I : Set (Set Ω)) := (Set.compl_eq_univ_sdiff A).trans hI_eq
  -- (4) monotonicity, since `E ⊆ ⋃ n, B n`
  have step4 :
      PStar h (E ∩ A) + PStar h (E ∩ Aᶜ) ≤
        PStar h ((⋃ n, B n) ∩ A) + PStar h ((⋃ n, B n) ∩ Aᶜ) := by
    gcongr
  -- (5) distribute the intersections over the unions
  have hdistA : (⋃ n, B n) ∩ A = ⋃ n, B n ∩ A := Set.iUnion_inter A B
  have hdistAc : (⋃ n, B n) ∩ Aᶜ = ⋃ n, ⋃ K ∈ I, B n ∩ K := by
    ext x
    simp only [hAc_eq, mem_inter_iff, mem_iUnion, mem_sUnion, Finset.mem_coe, exists_prop]
    constructor
    · rintro ⟨⟨n, hxn⟩, K, hK, hxK⟩
      exact ⟨n, K, hK, hxn, hxK⟩
    · rintro ⟨n, K, hK, hxn, hxK⟩
      exact ⟨⟨n, hxn⟩, K, hK, hxK⟩
  -- (6) countable (and finite) subadditivity, then evaluate `PStar` on `J`-members as `P`
  have hmemA : ∀ n, B n ∩ A ∈ J := fun n => h.semialgebra.inter_mem _ (hBJ n) _ hA
  have hmemK : ∀ n, ∀ K ∈ I, B n ∩ K ∈ J :=
    fun n K hK => h.semialgebra.inter_mem _ (hBJ n) _ (hI_sub hK)
  have step6a : PStar h (⋃ n, B n ∩ A) ≤ ∑' n, P (B n ∩ A) := by
    calc PStar h (⋃ n, B n ∩ A) ≤ ∑' n, PStar h (B n ∩ A) := PStar_iUnion_le h _
      _ = ∑' n, P (B n ∩ A) := by
        exact tsum_congr fun n => PStar_eq_of_mem h (hmemA n)
  have step6b : PStar h (⋃ n, ⋃ K ∈ I, B n ∩ K) ≤ ∑' n, ∑ K ∈ I, P (B n ∩ K) := by
    calc PStar h (⋃ n, ⋃ K ∈ I, B n ∩ K)
        ≤ ∑' n, PStar h (⋃ K ∈ I, B n ∩ K) := PStar_iUnion_le h _
      _ ≤ ∑' n, ∑ K ∈ I, PStar h (B n ∩ K) := by
          refine tsum_le_tsum fun n => ?_
          simpa using measure_biUnion_finset_le I (fun K => B n ∩ K)
      _ = ∑' n, ∑ K ∈ I, P (B n ∩ K) := by
          refine tsum_congr fun n => Finset.sum_congr rfl fun K hK => ?_
          exact PStar_eq_of_mem h (hmemK n K hK)
  -- (7) finite superadditivity: for each `n`, `{B n ∩ A} ∪ {B n ∩ K : K ∈ I}` partitions `B n`
  have hAK_disj : ∀ K ∈ I, Disjoint A K := by
    intro K hK
    have hKAc : K ⊆ Aᶜ := hAc_eq ▸ Set.subset_sUnion_of_mem hK
    exact Set.disjoint_left.mpr fun x hxA hxK => (hKAc hxK) hxA
  have hAnotI : A ∉ I := fun hmem => hAne (disjoint_self.mp (hAK_disj A hmem))
  have step7 : ∀ n, P (B n ∩ A) + ∑ K ∈ I, P (B n ∩ K) ≤ P (B n) := by
    intro n
    set Afam : Set Ω → Set Ω := fun S => B n ∩ S with hAfam
    set s : Finset (Set Ω) := insert A I with hs_def
    have hsum_eq : ∑ i ∈ s, P (Afam i) = P (B n ∩ A) + ∑ K ∈ I, P (B n ∩ K) := by
      rw [hs_def, Finset.sum_insert hAnotI]
    have hunion : ⋃ i ∈ s, Afam i = B n := by
      rw [hs_def]
      apply Set.Subset.antisymm
      · intro x hx
        simp only [Set.mem_iUnion, Finset.mem_insert, exists_prop] at hx
        obtain ⟨i, _, hxi⟩ := hx
        exact hxi.1
      · intro x hxB
        simp only [Set.mem_iUnion, Finset.mem_insert, exists_prop]
        by_cases hxA : x ∈ A
        · exact ⟨A, Or.inl rfl, hxB, hxA⟩
        · have hxAc : x ∈ Aᶜ := hxA
          rw [hAc_eq, Set.mem_sUnion] at hxAc
          obtain ⟨K, hK, hxK⟩ := hxAc
          exact ⟨K, Or.inr hK, hxB, hxK⟩
    have hmem : ∀ i ∈ s, Afam i ∈ J := by
      intro i hi
      rw [hs_def] at hi
      simp only [Finset.mem_insert] at hi
      rcases hi with rfl | hi
      · exact h.semialgebra.inter_mem _ (hBJ n) _ hA
      · exact h.semialgebra.inter_mem _ (hBJ n) _ (hI_sub hi)
    have hdisj : (↑s : Set (Set Ω)).PairwiseDisjoint Afam := by
      intro i hi j hj hij
      rw [hs_def] at hi hj
      simp only [Finset.coe_insert, Set.mem_insert_iff, Finset.mem_coe] at hi hj
      rcases hi with rfl | hi <;> rcases hj with rfl | hj
      · exact absurd rfl hij
      · exact Set.disjoint_left.mpr fun x hxA hxK =>
          Set.disjoint_left.mp (hAK_disj j hj) hxA.2 hxK.2
      · exact Set.disjoint_left.mpr fun x hxK hxA =>
          Set.disjoint_left.mp (hAK_disj i hi) hxA.2 hxK.2
      · exact Set.disjoint_left.mpr fun x hxi hxj =>
          Set.disjoint_left.mp
            (hI_disj (Finset.mem_coe.mpr hi) (Finset.mem_coe.mpr hj) hij) hxi.2 hxj.2
    have hcov_s : (⋃ i ∈ s, Afam i) ∈ J := by rw [hunion]; exact hBJ n
    have hfs : ∑ i ∈ s, P (Afam i) ≤ P (⋃ i ∈ s, Afam i) :=
      h.finite_superadd s Afam hmem hcov_s hdisj
    rwa [hunion, hsum_eq] at hfs
  -- (8) assemble: the chain of inequalities gives the result within `ε`, and `ε` is arbitrary
  calc PStar h (E ∩ A) + PStar h (E ∩ Aᶜ)
      ≤ PStar h ((⋃ n, B n) ∩ A) + PStar h ((⋃ n, B n) ∩ Aᶜ) := step4
    _ = PStar h (⋃ n, B n ∩ A) + PStar h (⋃ n, ⋃ K ∈ I, B n ∩ K) := by rw [hdistA, hdistAc]
    _ ≤ ∑' n, P (B n ∩ A) + ∑' n, ∑ K ∈ I, P (B n ∩ K) := add_le_add step6a step6b
    _ = ∑' n, (P (B n ∩ A) + ∑ K ∈ I, P (B n ∩ K)) := (tsum_add ..).symm
    _ ≤ ∑' n, P (B n) := tsum_le_tsum step7
    _ ≤ PStar h E + ε := hBsum.le

/-- **Corollary 2.5.4, hypotheses.** The variation of the Extension Theorem: finite
superadditivity and countable monotonicity of `P` can be replaced by a single countable
additivity condition. (Kept ℕ-indexed only, not `{ι : Type*}`-polymorphic: a structure
field's auto-bound universe is fixed once for the whole declaration, not re-generalized per
call site, so a polymorphic `ι` here would hit the same issue `ExtensionHyps.finite_superadd`
originally did, before it was simplified to a fixed `Finset (Set Ω)`.) -/
structure CountableAdditivityHyps (J : Set (Set Ω)) (P : Set Ω → ℝ≥0∞) : Prop where
  semialgebra : IsSemialgebra J
  P_empty : P ∅ = 0
  P_univ : P Set.univ = 1
  countable_additive : ∀ A : ℕ → Set Ω, (∀ n, A n ∈ J) →
      Pairwise (Function.onFun Disjoint A) → (⋃ n, A n) ∈ J →
      P (⋃ n, A n) = ∑' n, P (A n)

private theorem List.getD_mem_of_lt {α} (l : List α) (d : α) (n : ℕ) (h : n < l.length) :
    l.getD n d ∈ l := by
  induction l generalizing n with
  | nil => simp at h
  | cons a t ih =>
    cases n with
    | zero => simp
    | succ k =>
      simp only [List.getD_cons_succ]
      exact List.mem_cons_of_mem a (ih k (by simpa using h))

private theorem List.getD_injective_of_nodup {α} (l : List α) (hl : l.Nodup) (d : α) :
    ∀ m n, m < l.length → n < l.length → l.getD m d = l.getD n d → m = n := by
  induction l with
  | nil => intro m n hm _ _; simp at hm
  | cons a t ih =>
    intro m n hm hn he
    cases m with
    | zero =>
      cases n with
      | zero => rfl
      | succ k =>
        exfalso
        simp only [List.getD_cons_zero, List.getD_cons_succ] at he
        exact (List.nodup_cons.mp hl).1 (he ▸ List.getD_mem_of_lt t d k (by simpa using hn))
    | succ j =>
      cases n with
      | zero =>
        exfalso
        simp only [List.getD_cons_zero, List.getD_cons_succ] at he
        exact (List.nodup_cons.mp hl).1 (he ▸ List.getD_mem_of_lt t d j (by simpa using hm))
      | succ k =>
        simp only [List.getD_cons_succ] at he
        have := ih (List.nodup_cons.mp hl).2 j k (by simpa using hm) (by simpa using hn) he
        omega

private theorem List.sum_eq_sum_range_getD {α M} [AddCommMonoid M] (l : List α) (f : α → M)
    (d : α) : (l.map f).sum = ∑ n ∈ Finset.range l.length, f (l.getD n d) := by
  induction l with
  | nil => simp
  | cons a t ih =>
    rw [List.map_cons, List.sum_cons, List.length_cons, Finset.sum_range_succ']
    simp only [List.getD_cons_succ, List.getD_cons_zero]
    rw [ih, add_comm]

/-- Finite additivity follows from countable additivity by padding a finite disjoint
family out to an $\mathbb{N}$-indexed one with $\emptyset$s (via an explicit `List`
enumeration of the `Finset`), which contribute nothing since $\mathbf{P}(\emptyset) = 0$. -/
theorem CountableAdditivityHyps.finite_additive (hc : CountableAdditivityHyps J P) :
    ∀ (s : Finset (Set Ω)) (A : Set Ω → Set Ω), (∀ i ∈ s, A i ∈ J) →
      (⋃ i ∈ s, A i) ∈ J → (↑s : Set (Set Ω)).PairwiseDisjoint A →
      ∑ i ∈ s, P (A i) = P (⋃ i ∈ s, A i) := by
  intro s A hmem hcov hdisj
  classical
  set l := s.toList with hl_def
  have hl_mem : ∀ x, x ∈ l ↔ x ∈ s := fun x => Finset.mem_toList
  have hl_nodup : l.Nodup := s.nodup_toList
  set B : ℕ → Set Ω := fun n => if n < l.length then A (l.getD n ∅) else ∅ with hB_def
  have hBmem : ∀ n, B n ∈ J := by
    intro n
    rw [hB_def]; dsimp only
    split
    · next h => exact hmem _ ((hl_mem _).mp (List.getD_mem_of_lt l ∅ n h))
    · exact hc.semialgebra.toIsSetSemiring.empty_mem
  have hBdisj : Pairwise (Function.onFun Disjoint B) := by
    intro m n hmn
    rw [Function.onFun, hB_def]; dsimp only
    split
    · next hm =>
      split
      · next hn =>
        refine hdisj ((hl_mem _).mp (List.getD_mem_of_lt l ∅ m hm))
          ((hl_mem _).mp (List.getD_mem_of_lt l ∅ n hn)) fun he => hmn ?_
        exact List.getD_injective_of_nodup l hl_nodup ∅ m n hm hn he
      · exact Set.disjoint_empty _
    · exact Set.empty_disjoint _
  have hBunion : ⋃ n, B n = ⋃ i ∈ s, A i := by
    ext x
    simp only [Set.mem_iUnion]
    constructor
    · rintro ⟨n, hx⟩
      rw [hB_def] at hx; dsimp only at hx
      split at hx
      · next h => exact ⟨_, (hl_mem _).mp (List.getD_mem_of_lt l ∅ n h), hx⟩
      · simp at hx
    · rintro ⟨i, hi, hx⟩
      have hil : i ∈ l := (hl_mem i).mpr hi
      obtain ⟨n, hget⟩ := List.mem_iff_get.mp hil
      refine ⟨n.1, ?_⟩
      rw [hB_def]; dsimp only
      rw [if_pos n.2]
      have heq : l.getD n.1 ∅ = l.get n := by
        simp [List.getD_eq_getElem?_getD, List.get_eq_getElem]
      rw [heq, hget]
      exact hx
  have key := hc.countable_additive B hBmem hBdisj (hBunion ▸ hcov)
  rw [hBunion] at key
  have hzero : ∀ n ∉ Finset.range l.length, P (B n) = 0 := by
    intro n hn
    simp only [Finset.mem_range, not_lt] at hn
    rw [hB_def]; dsimp only
    rw [if_neg (by omega)]
    exact hc.P_empty
  rw [tsum_eq_sum hzero] at key
  have hsum_eq : ∑ n ∈ Finset.range l.length, P (B n) = ∑ i ∈ s, P (A i) := by
    rw [← Finset.sum_map_toList s (fun i => P (A i)), ← hl_def,
      List.sum_eq_sum_range_getD l (fun i => P (A i)) ∅]
    apply Finset.sum_congr rfl
    intro n hn
    simp only [Finset.mem_range] at hn
    rw [hB_def]; dsimp only
    rw [if_pos hn]
  rw [hsum_eq] at key
  exact key.symm

theorem CountableAdditivityHyps.finite_superadd (hc : CountableAdditivityHyps J P) :
    ∀ (s : Finset (Set Ω)) (A : Set Ω → Set Ω), (∀ i ∈ s, A i ∈ J) →
      (⋃ i ∈ s, A i) ∈ J → (↑s : Set (Set Ω)).PairwiseDisjoint A →
      ∑ i ∈ s, P (A i) ≤ P (⋃ i ∈ s, A i) :=
  fun s A hmem hcov hdisj => (hc.finite_additive s A hmem hcov hdisj).le

/-- **"Variation of Extension Theorem: continued (II)".** If a finite pairwise-disjoint
collection of $\mathcal{J}$-members has its union contained in some $B \in \mathcal{J}$, the
sum of their $\mathbf{P}$-values is at most $\mathbf{P}(B)$: extend the collection by the
semialgebra-partition of $B$'s remainder (`IsSetSemiring.disjointOfDiffUnion`), apply
`finite_additive` to the combined finite partition of `B`, then drop the extra nonnegative
terms. -/
theorem CountableAdditivityHyps.sum_le_of_subset_mem (hc : CountableAdditivityHyps J P)
    (B : Set Ω) (hB : B ∈ J) (T : Finset (Set Ω)) (hT : ↑T ⊆ J)
    (hTdisj : (↑T : Set (Set Ω)).PairwiseDisjoint id)
    (hTsub : ⋃₀ (↑T : Set (Set Ω)) ⊆ B) (hTempty : (∅ : Set Ω) ∉ T) :
    ∑ k ∈ T, P k ≤ P B := by
  classical
  have hJsemi := hc.semialgebra.toIsSetSemiring
  set T' := hJsemi.disjointOfDiffUnion hB hT with hT'_def
  have hT'_sub : ↑T' ⊆ J := hJsemi.disjointOfDiffUnion_subset hB hT
  have hT'_disj : (↑T' : Set (Set Ω)).PairwiseDisjoint id :=
    hJsemi.pairwiseDisjoint_disjointOfDiffUnion hB hT
  have hT'_eq : B \ ⋃₀ (↑T : Set (Set Ω)) = ⋃₀ (↑T' : Set (Set Ω)) :=
    hJsemi.sdiff_sUnion_eq_sUnion_disjointOfDiffUnion hB hT
  -- `T` and `T'` are disjoint as Finsets (a shared element would have to be `∅`)
  have hTT'_disj : Disjoint T T' := by
    rw [Finset.disjoint_left]
    intro x hxT hxT'
    have h1 : x ⊆ ⋃₀ (↑T : Set (Set Ω)) := Set.subset_sUnion_of_mem hxT
    have h2 : x ⊆ B \ ⋃₀ (↑T : Set (Set Ω)) := hT'_eq ▸ Set.subset_sUnion_of_mem hxT'
    have hxempty : x ⊆ (∅ : Set Ω) := fun a ha => absurd (h1 ha) (h2 ha).2
    exact hTempty (Set.subset_empty_iff.mp hxempty ▸ hxT)
  have hunion : (⋃ i ∈ T ∪ T', (id : Set Ω → Set Ω) i) = B := by
    have hB' : B = ⋃₀ (↑T : Set (Set Ω)) ∪ (B \ ⋃₀ (↑T : Set (Set Ω))) :=
      (Set.union_diff_cancel hTsub).symm
    rw [hB', hT'_eq]
    ext x
    simp only [Set.mem_iUnion, Finset.mem_union, Set.mem_union, Set.mem_sUnion, Finset.mem_coe,
      id_eq]
    constructor
    · rintro ⟨i, (hi | hi), hx⟩
      · exact Or.inl ⟨i, hi, hx⟩
      · exact Or.inr ⟨i, hi, hx⟩
    · rintro (⟨i, hi, hx⟩ | ⟨i, hi, hx⟩)
      · exact ⟨i, Or.inl hi, hx⟩
      · exact ⟨i, Or.inr hi, hx⟩
  have hdisj_all : (↑(T ∪ T') : Set (Set Ω)).PairwiseDisjoint (id : Set Ω → Set Ω) := by
    rw [Finset.coe_union]
    refine hTdisj.union hT'_disj (fun x hxT y hyT' _ => ?_)
    have hxsub : x ⊆ ⋃₀ (↑T : Set (Set Ω)) := Set.subset_sUnion_of_mem hxT
    have hysub : y ⊆ B \ ⋃₀ (↑T : Set (Set Ω)) := hT'_eq ▸ Set.subset_sUnion_of_mem hyT'
    exact Set.disjoint_left.mpr fun a ha hay => (hysub hay).2 (hxsub ha)
  have hmemJ : ∀ i ∈ T ∪ T', (id : Set Ω → Set Ω) i ∈ J := by
    intro i hi
    rcases Finset.mem_union.mp hi with h | h
    · exact hT h
    · exact hT'_sub h
  have key := hc.finite_additive (T ∪ T') id hmemJ (hunion ▸ hB) hdisj_all
  rw [hunion] at key
  calc ∑ k ∈ T, P k ≤ ∑ k ∈ T ∪ T', P k := by
        apply Finset.sum_le_sum_of_subset_of_nonneg Finset.subset_union_left
        intro i _ _; exact zero_le
    _ = P B := key

/-- Plain monotonicity (special case of `sum_le_of_subset_mem` with a singleton `T`). -/
theorem CountableAdditivityHyps.mono (hc : CountableAdditivityHyps J P) {A B : Set Ω}
    (hA : A ∈ J) (hB : B ∈ J) (hAB : A ⊆ B) : P A ≤ P B := by
  classical
  rcases eq_or_ne A ∅ with rfl | hAne
  · rw [hc.P_empty]; exact zero_le
  · have := hc.sum_le_of_subset_mem B hB {A} (by simpa using hA)
      (by simp [Set.PairwiseDisjoint, Set.Pairwise]) (by simpa using hAB)
      (by simpa using hAne)
    simpa using this

/-- **"Variation of Extension Theorem: continued (III)".** Countable monotonicity follows
from countable additivity. Mirrors the slide's own construction: disjointify the cover
(`B'_n := A ∩ B_n`, `C_n := B'_n \ ⋃_{i<n} B'_i`, exactly as in `M_iUnion`'s proof), decompose
each `C_n` into a finite collection of $\mathcal{J}$-pieces via the semialgebra property
(`IsSetSemiring.disjointOfDiffUnion`), then flatten the resulting $(n, j)$ double index into a
single $\mathbb{N}$-sequence (via `Nat.pairEquiv`) to apply countable additivity once, and
regroup the sum (`tsum_prod'`) back by `n` to compare against `P (B n)`. -/
theorem CountableAdditivityHyps.countable_monotone (hc : CountableAdditivityHyps J P) :
    ∀ (A : Set Ω) (B : ℕ → Set Ω), A ∈ J → (∀ i, B i ∈ J) →
      A ⊆ ⋃ i, B i → P A ≤ ∑' i, P (B i) := by
  intro A B hA hBmem hcov
  classical
  have hJsemi := hc.semialgebra.toIsSetSemiring
  set B' : ℕ → Set Ω := fun n => A ∩ B n with hB'_def
  have hB'mem : ∀ n, B' n ∈ J := fun n => hJsemi.inter_mem _ hA _ (hBmem n)
  have hB'union : ⋃ n, B' n = A := by
    rw [hB'_def]
    simp_rw [← Set.inter_iUnion]
    exact Set.inter_eq_left.mpr hcov
  -- disjointify, exactly as in `M_iUnion`'s proof
  set C : ℕ → Set Ω := disjointed B' with hC_def
  have hCunion : ⋃ n, C n = A := by rw [hC_def, iUnion_disjointed, hB'union]
  have hCdisj : Pairwise (Function.onFun Disjoint C) := disjoint_disjointed B'
  have hCsub : ∀ n, C n ⊆ B' n := fun n => disjointed_subset B' n
  have hCeq : ∀ n, C n = B' n \ ⋃ i ∈ Finset.range n, B' i := by
    intro n
    rw [hC_def, disjointed_eq_inter_compl]
    ext x
    simp only [mem_diff, mem_inter_iff, mem_compl_iff, mem_iInter, Finset.mem_range, mem_iUnion,
      not_exists]
  -- per-`n` finite semialgebra decomposition of `C n` ("Property of Semialgebra")
  set I : ℕ → Finset (Set Ω) := fun n => Finset.image B' (Finset.range n) with hI_def
  have hI_sub : ∀ n, (↑(I n) : Set (Set Ω)) ⊆ J := by
    intro n
    rw [hI_def, Finset.coe_image]
    rintro _ ⟨i, _, rfl⟩
    exact hB'mem i
  have hI_eq : ∀ n, ⋃₀ (↑(I n) : Set (Set Ω)) = ⋃ i ∈ Finset.range n, B' i := by
    intro n
    rw [hI_def, Finset.coe_image, Set.sUnion_image]
    simp
  set T : ℕ → Finset (Set Ω) := fun n => hJsemi.disjointOfDiffUnion (hB'mem n) (hI_sub n)
    with hT_def
  have hT_sub : ∀ n, (↑(T n) : Set (Set Ω)) ⊆ J := fun n =>
    hJsemi.disjointOfDiffUnion_subset (hB'mem n) (hI_sub n)
  have hT_disj : ∀ n, (↑(T n) : Set (Set Ω)).PairwiseDisjoint id := fun n =>
    hJsemi.pairwiseDisjoint_disjointOfDiffUnion (hB'mem n) (hI_sub n)
  have hT_empty : ∀ n, (∅ : Set Ω) ∉ T n := fun n =>
    hJsemi.empty_notMem_disjointOfDiffUnion (hB'mem n) (hI_sub n)
  have hT_eq : ∀ n, C n = ⋃₀ (↑(T n) : Set (Set Ω)) := by
    intro n
    rw [hCeq n, ← hI_eq n]
    exact hJsemi.sdiff_sUnion_eq_sUnion_disjointOfDiffUnion (hB'mem n) (hI_sub n)
  -- flatten `(n, j) ↦ Set Ω` into a single `ℕ`-indexed sequence via `Nat.pairEquiv`
  set l : ℕ → List (Set Ω) := fun n => (T n).toList with hl_def
  set D : ℕ × ℕ → Set Ω := fun p => if h : p.2 < (l p.1).length then (l p.1).getD p.2 ∅ else ∅
    with hD_def
  set E : ℕ → Set Ω := fun k => D (Nat.pairEquiv.symm k) with hE_def
  have hDmem : ∀ p, D p ∈ J := by
    intro p
    rw [hD_def]; dsimp only
    split
    · next h => exact hT_sub p.1 ((Finset.mem_toList).mp (List.getD_mem_of_lt _ ∅ _ h))
    · exact hJsemi.empty_mem
  have hEmem : ∀ k, E k ∈ J := fun k => hDmem _
  have hDsub : ∀ n j, D (n, j) ⊆ C n := by
    intro n j
    rw [hD_def]; dsimp only
    split
    · next h => rw [hT_eq n]; exact Set.subset_sUnion_of_mem (Finset.mem_toList.mp
        (List.getD_mem_of_lt _ ∅ _ h))
    · exact Set.empty_subset _
  have hDdisj : ∀ p q, p ≠ q → Disjoint (D p) (D q) := by
    intro ⟨n, i⟩ ⟨m, j⟩ hpq
    by_cases hnm : n = m
    · subst hnm
      have hij : i ≠ j := fun h => hpq (by simp [h])
      rw [hD_def]; dsimp only
      split
      · next hi =>
        split
        · next hj =>
          have h1 := Finset.mem_toList.mp (List.getD_mem_of_lt (l n) ∅ i hi)
          have h2 := Finset.mem_toList.mp (List.getD_mem_of_lt (l n) ∅ j hj)
          have hne : (l n).getD i ∅ ≠ (l n).getD j ∅ := by
            intro he
            exact hij (List.getD_injective_of_nodup (l n) ((T n).nodup_toList) ∅ i j hi hj he)
          exact hT_disj n h1 h2 hne
        · exact Set.disjoint_empty _
      · exact Set.empty_disjoint _
    · exact (hCdisj hnm).mono (hDsub n i) (hDsub m j)
  have hEdisj : Pairwise (Function.onFun Disjoint E) := by
    intro k k' hk
    exact hDdisj _ _ (fun he => hk (Nat.pairEquiv.symm.injective he))
  have hEunion : ⋃ k, E k = A := by
    rw [hE_def, Nat.pairEquiv.symm.surjective.iUnion_comp D, ← hCunion]
    ext x
    simp only [mem_iUnion, Prod.exists]
    constructor
    · rintro ⟨n, j, hx⟩
      exact ⟨n, hDsub n j hx⟩
    · rintro ⟨n, hx⟩
      have hCn := hT_eq n ▸ hx
      rw [Set.mem_sUnion] at hCn
      obtain ⟨K, hK, hxK⟩ := hCn
      have hKl : K ∈ l n := Finset.mem_toList.mpr hK
      obtain ⟨j, hget⟩ := List.mem_iff_get.mp hKl
      refine ⟨n, j.1, ?_⟩
      rw [hD_def]; dsimp only
      rw [dif_pos j.2]
      have heq : (l n).getD j.1 ∅ = (l n).get j := by
        simp [List.getD_eq_getElem?_getD, List.get_eq_getElem]
      rw [heq, hget]
      exact hxK
  have key := hc.countable_additive E hEmem hEdisj (hEunion ▸ hA)
  rw [hEunion] at key
  have hregroup : ∑' k, P (E k) = ∑' n, ∑' j, P (D (n, j)) := by
    rw [hE_def, Equiv.tsum_eq Nat.pairEquiv.symm (fun p => P (D p))]
    exact tsum_prod'
  rw [hregroup] at key
  have hinner : ∀ n, ∑' j, P (D (n, j)) = ∑ k ∈ T n, P k := by
    intro n
    have hzero : ∀ j ∉ Finset.range (l n).length, P (D (n, j)) = 0 := by
      intro j hj
      simp only [Finset.mem_range, not_lt] at hj
      rw [hD_def]; dsimp only
      rw [dif_neg (by omega)]
      exact hc.P_empty
    rw [tsum_eq_sum hzero]
    rw [← Finset.sum_map_toList (T n) (fun k => P k),
      List.sum_eq_sum_range_getD (T n).toList (fun k => P k) ∅]
    apply Finset.sum_congr rfl
    intro j hj
    simp only [Finset.mem_range] at hj
    rw [hD_def]; dsimp only
    rw [dif_pos hj]
  simp_rw [hinner] at key
  calc P A = ∑' n, ∑ k ∈ T n, P k := key
    _ ≤ ∑' n, P (B' n) := by
        apply tsum_le_tsum
        intro n
        exact hc.sum_le_of_subset_mem (B' n) (hB'mem n) (T n) (hT_sub n) (hT_disj n)
          (hT_eq n ▸ hCsub n) (hT_empty n)
    _ ≤ ∑' n, P (B n) := by
        apply tsum_le_tsum
        intro n
        exact hc.mono (hB'mem n) (hBmem n) (Set.inter_subset_right)

/-- **Corollary 2.5.4.** Packaging the four derivations above: countable additivity hypotheses
suffice to build a full `ExtensionHyps`. -/
theorem CountableAdditivityHyps.toExtensionHyps (hc : CountableAdditivityHyps J P) :
    ExtensionHyps J P where
  semialgebra := hc.semialgebra
  P_empty := hc.P_empty
  P_univ := hc.P_univ
  finite_superadd := hc.finite_superadd
  countable_monotone := hc.countable_monotone

/-- **Proposition 2.5.7 (Uniqueness of Extension).** If `Q` is a probability measure on a
$`\sigma`-algebra $`\mathcal{F}` with $`\mathcal{J} \subseteq \mathcal{F} \subseteq \mathcal{M}`
(as collections of measurable sets) and `Q` agrees with `P` on $`\mathcal{J}`, then `Q` agrees
with $`\mathbf{P}^*` on all of $`\mathcal{F}`. Mirrors the slide's own two-step proof: first,
$`\mathbf{P}^*(A) \geq Q(A)` for *every* set `A` (not just $`A \in \mathcal{F}`), via the
$`\mathbf{P}^*`-infimum formula together with `Q`'s countable subadditivity and monotonicity
(both free, unconditional facts about any Mathlib `Measure`, exactly as the slide cites them
parenthetically without proof); second, apply this to both `A` and `Aᶜ` and combine with
"probability of complement = 1 − probability" (for both `Q` and $`\mathbf{P}^*`) to upgrade
the inequality to equality. -/
theorem uniqueness_of_extension (h : ExtensionHyps J P)
    {F : MeasurableSpace Ω} (hJF : ∀ A ∈ J, MeasurableSet[F] A) (hFM : F ≤ M h)
    (Q : @MeasureTheory.Measure Ω F) [@MeasureTheory.IsProbabilityMeasure Ω F Q]
    (hQP : ∀ A ∈ J, Q A = P A) :
    ∀ A, MeasurableSet[F] A → Q A = PStar h A := by
  have step1 : ∀ A : Set Ω, Q A ≤ PStar h A := by
    intro A
    rw [PStar_eq_iInf]
    refine le_iInf fun t => le_iInf fun ht => le_iInf fun hcov => ?_
    calc Q A ≤ Q (⋃ i, t i) := measure_mono hcov
      _ ≤ ∑' i, Q (t i) := measure_iUnion_le t
      _ = ∑' i, P (t i) := tsum_congr fun i => hQP (t i) (ht i)
  intro A hA
  have hAM : MeasurableSet[M h] A := hFM A hA
  have hQsum : Q A + Q Aᶜ = 1 := by
    rw [@measure_add_measure_compl Ω F Q A hA]
    exact @MeasureTheory.measure_univ Ω F Q _
  have hPsum : PStar h A + PStar h Aᶜ = 1 := by
    have hcomp := (PStar h).isCaratheodory_iff.mp hAM Set.univ
    rw [Set.univ_inter, ← Set.compl_eq_univ_sdiff] at hcomp
    rw [← hcomp, PStar_eq_of_mem h h.semialgebra.univ_mem, h.P_univ]
  have h1 : Q A ≤ PStar h A := step1 A
  have h2 : Q Aᶜ ≤ PStar h Aᶜ := step1 Aᶜ
  have hQAfin : Q A ≠ ⊤ := fun htop => by simp [htop] at hQsum
  have hQAcfin : Q Aᶜ ≠ ⊤ := fun htop => by simp [htop] at hQsum
  have hPAfin : PStar h A ≠ ⊤ := fun htop => by simp [htop] at hPsum
  have hPAcfin : PStar h Aᶜ ≠ ⊤ := fun htop => by simp [htop] at hPsum
  have hreal : (Q A).toReal + (Q Aᶜ).toReal = (PStar h A).toReal + (PStar h Aᶜ).toReal := by
    rw [← ENNReal.toReal_add hQAfin hQAcfin, ← ENNReal.toReal_add hPAfin hPAcfin, hQsum, hPsum]
  have hle1 : (Q A).toReal ≤ (PStar h A).toReal := ENNReal.toReal_mono hPAfin h1
  have hle2 : (Q Aᶜ).toReal ≤ (PStar h Aᶜ).toReal := ENNReal.toReal_mono hPAcfin h2
  have heq : (Q A).toReal = (PStar h A).toReal := by linarith
  exact (ENNReal.toReal_eq_toReal_iff' hQAfin hPAfin).mp heq

/-- **Corollary 2.5.8.** Let $`\mathcal{J}` be a semialgebra and $`\mathcal{F}` the
$`\sigma`-algebra generated by $`\mathcal{J}`. If `Pm` and `Q` are two probability measures
over $`\mathcal{F}` that agree with `P` on $`\mathcal{J}`, then they agree on all of
$`\mathcal{F}`. A direct corollary of Proposition 2.5.7: apply it twice (once with `Pm`, once
with `Q`, both against the extension's own $`\mathbf{P}^*`) and chain by transitivity — exactly
as the slide's statement, with $`\mathbf{P}^*` an incidental intermediary that cancels out. -/
theorem corollary_2_5_8 (h : ExtensionHyps J P)
    {F : MeasurableSpace Ω} (hF : F = MeasurableSpace.generateFrom J)
    (Pm : @MeasureTheory.Measure Ω F) [@MeasureTheory.IsProbabilityMeasure Ω F Pm]
    (hPmP : ∀ A ∈ J, Pm A = P A)
    (Q : @MeasureTheory.Measure Ω F) [@MeasureTheory.IsProbabilityMeasure Ω F Q]
    (hQP : ∀ A ∈ J, Q A = P A) :
    ∀ A, MeasurableSet[F] A → Pm A = Q A := by
  have hJF : ∀ A ∈ J, MeasurableSet[F] A :=
    fun A hA => hF ▸ MeasurableSpace.measurableSet_generateFrom hA
  have hFM : F ≤ M h := hF ▸ MeasurableSpace.generateFrom_le (fun A hA => J_subset_M h hA)
  intro A hA
  exact (uniqueness_of_extension h hJF hFM Pm hPmP A hA).trans
    (uniqueness_of_extension h hJF hFM Q hQP A hA).symm

/-! ## Phase 5: application to the uniform measure on `[0,1]`

Everything below is self-contained under its own names (`Pt`, `JIvl`, `PIvl`, ...), distinct
from the generic `Ω`/`J`/`P` variables used throughout the rest of this file, since this is a
genuinely new instantiation of the extension theorem (not a further consequence of an arbitrary
`ExtensionHyps`). -/

/-- **General fact (not specific to this file's interval application): the preimage of a
semiring of sets under any function is a semiring of sets.** Used below to transport Mathlib's
ready-made `IsSetSemiring.Ioc` fact from `ℝ` to `Pt` via `Subtype.val`, rather than re-deriving
semialgebra closure by hand for a bespoke 4-type interval representation (which is what led to
the boundary-mismatch gap found while attempting Exercise 2.4.3(a) under that representation —
see the discussion recorded in the plan file). Preimage commutes with `∩`, `\\`, and arbitrary
unions for *any* function, with no injectivity needed, which is what makes this transport work
for free. -/
theorem MeasureTheory.IsSetSemiring.preimage {α β : Type*} {D : Set (Set β)} (f : α → β)
    (hD : IsSetSemiring D) :
    IsSetSemiring {S : Set α | ∃ t ∈ D, S = f ⁻¹' t} := by
  constructor
  · exact ⟨∅, hD.empty_mem, (Set.preimage_empty).symm⟩
  · rintro s ⟨s₀, hs₀, rfl⟩ t ⟨t₀, ht₀, rfl⟩
    exact ⟨s₀ ∩ t₀, hD.inter_mem s₀ hs₀ t₀ ht₀, (Set.preimage_inter).symm⟩
  · rintro s ⟨s₀, hs₀, rfl⟩ t ⟨t₀, ht₀, rfl⟩
    obtain ⟨I₀, hI₀sub, hI₀disj, hI₀eq⟩ := hD.sdiff_eq_sUnion' s₀ hs₀ t₀ ht₀
    refine ⟨I₀.image (f ⁻¹' ·), ?_, ?_, ?_⟩
    · intro u hu
      simp only [Finset.coe_image, Set.mem_image, Finset.mem_coe] at hu
      obtain ⟨u₀, hu₀, rfl⟩ := hu
      exact ⟨u₀, hI₀sub hu₀, rfl⟩
    · intro u hu v hv huv
      simp only [Finset.coe_image, Set.mem_image, Finset.mem_coe] at hu hv
      obtain ⟨u₀, hu₀, rfl⟩ := hu
      obtain ⟨v₀, hv₀, rfl⟩ := hv
      have hne : u₀ ≠ v₀ := fun h => huv (h ▸ rfl)
      have hd0 : Disjoint u₀ v₀ := hI₀disj hu₀ hv₀ hne
      simp only [Function.onFun, id]
      rw [Set.disjoint_iff_inter_eq_empty] at hd0 ⊢
      rw [← Set.preimage_inter, hd0, Set.preimage_empty]
    · rw [← Set.preimage_sdiff, hI₀eq]
      ext x
      simp only [Finset.coe_image, Finset.mem_coe, Set.mem_iUnion, Set.mem_preimage,
        Set.sUnion_eq_biUnion, Set.mem_image]
      constructor
      · rintro ⟨i, hi, hx⟩
        exact ⟨f ⁻¹' i, ⟨i, hi, rfl⟩, hx⟩
      · rintro ⟨S, ⟨i, hi, hSeq⟩, hx⟩
        rw [← hSeq] at hx
        exact ⟨i, hi, hx⟩

namespace UniformMeasure

open unitInterval

/-- The sample space, $`\Omega = [0,1]`$. -/
abbrev Pt := ↥unitInterval

/-- **The interval $`(a,b]`$, pulled back to `Pt` via the subtype inclusion.** This is a
*single, consistent* convention — always half-open, right-closed — rather than the earlier
4-type (`Icc`/`Ico`/`Ioc`/`Ioo`) "sandwich" representation. That representation let the
openness/closedness at a shared boundary point disagree between two intervals (e.g. `[0,0.6]`
closed vs. `[0.3,0.6)` half-open both satisfy Exercise 2.4.3(a)'s hypotheses, yet
`[0,0.6] \ [0.3,0.6) = [0,0.3) ∪ {0.6}` is not an interval at all), which is exactly the gap
found while formalizing Exercise 2.4.3(a) and documented in the plan file. A uniform convention
removes that gap outright. Taking `a < 0` recovers the single missing case — `Ivl a b` with
`a < 0` evaluates to the *closed* interval `[0,b]`, since every point of `Pt` already satisfies
`a < x`; this is what lets `Set.univ = Ivl (-1) 1` land in the family despite it being closed at
both ends (`Icc 0 1`), without needing a second interval "kind". -/
def Ivl (a b : ℝ) : Set Pt := Subtype.val ⁻¹' Set.Ioc a b

/-- **The interval semialgebra $`\mathcal{J}`$** (slide "Application of Extension Theorem:
Uniform Measure on `[0,1]`"), now provably a genuine semialgebra (not merely asserted, as
Exercise 2.2.3 leaves it) — see `isSetSemiring_JIvl` below. -/
def JIvl : Set (Set Pt) := {S | ∃ a b : ℝ, a ≤ b ∧ S = Ivl a b}

theorem JIvl_eq_preimage :
    JIvl = {S : Set Pt | ∃ t ∈ {s : Set ℝ | ∃ u v, u ≤ v ∧ s = Set.Ioc u v}, S = Subtype.val ⁻¹' t} := by
  ext S
  constructor
  · rintro ⟨a, b, hab, rfl⟩
    exact ⟨Set.Ioc a b, ⟨a, b, hab, rfl⟩, rfl⟩
  · rintro ⟨t, ⟨a, b, hab, rfl⟩, rfl⟩
    exact ⟨a, b, hab, rfl⟩

/-- **`JIvl` is a semiring of sets** — reusing Mathlib's ready `IsSetSemiring.Ioc` fact on `ℝ`
wholesale via `IsSetSemiring.preimage`, rather than re-deriving the 4-type combinatorics of
Exercise 2.2.3 (out of scope) by hand. This is the payoff of the single-convention redesign:
the semialgebra property that used to need an unproven assumption is now a two-line proof. -/
theorem isSetSemiring_JIvl : IsSetSemiring JIvl := by
  rw [JIvl_eq_preimage]
  exact IsSetSemiring.Ioc.preimage Subtype.val

/-- `Set.univ ∈ JIvl`, via the `a < 0` ("closed at the very bottom") case described in `Ivl`'s
docstring. Combined with `isSetSemiring_JIvl`, this gives the full `IsSemialgebra JIvl`. -/
theorem JIvl_univ_mem : (Set.univ : Set Pt) ∈ JIvl := by
  refine ⟨-1, 1, by norm_num, ?_⟩
  ext x
  simp only [Ivl, Set.mem_univ, true_iff, Set.mem_preimage, Set.mem_Ioc]
  exact ⟨by linarith [x.2.1], x.2.2⟩

/-- **The length content $`\mathbf{P}`$.** Defined via `sInf`/`sSup` of the real-valued image
of `S`, matching the slide's $`\mathbf{P}(I) = $ the length of $`I`$. -/
noncomputable def PIvl (S : Set Pt) : ℝ≥0∞ :=
  if S = ∅ then 0 else ENNReal.ofReal (sSup (Subtype.val '' S) - sInf (Subtype.val '' S))

theorem PIvl_empty : PIvl ∅ = 0 := by simp [PIvl]

theorem PIvl_univ : PIvl (Set.univ : Set Pt) = 1 := by
  have hne : (Set.univ : Set Pt) ≠ ∅ := by
    intro h
    exact (h ▸ Set.mem_univ (⟨0, by norm_num⟩ : Pt) : (⟨0, by norm_num⟩ : Pt) ∈ (∅ : Set Pt))
  rw [PIvl, if_neg hne]
  have himg : Subtype.val '' (Set.univ : Set Pt) = Set.Icc (0:ℝ) 1 := by
    rw [Set.image_univ, Subtype.range_val]
  rw [himg, csSup_Icc (by norm_num), csInf_Icc (by norm_num)]
  norm_num

/-- **Endpoint determination**, for the common case of both endpoints already in `[0,1]`
(all that's needed below): a nondegenerate `Ivl a b`'s `sInf`/`sSup` are exactly `a`, `b`. -/
theorem PIvl_endpoints {a b : ℝ} (ha : 0 ≤ a) (hab : a < b) (hb : b ≤ 1) :
    sInf (Subtype.val '' (Ivl a b)) = a ∧ sSup (Subtype.val '' (Ivl a b)) = b := by
  have hne : (Set.Ioo a b : Set ℝ).Nonempty := nonempty_Ioo.mpr hab
  have hval_sub1 : Set.Ioo a b ⊆ Subtype.val '' (Ivl a b) := by
    intro y hy
    have hymem : y ∈ Set.Icc (0:ℝ) 1 := ⟨by linarith [hy.1, ha], by linarith [hy.2, hb]⟩
    exact ⟨⟨y, hymem⟩, ⟨hy.1, hy.2.le⟩, rfl⟩
  have hval_sub2 : Subtype.val '' (Ivl a b) ⊆ Set.Icc a b := by
    rintro y ⟨z, hz, rfl⟩
    exact ⟨hz.1.le, hz.2⟩
  have hbdd : BddAbove (Subtype.val '' (Ivl a b)) := ⟨b, fun y hy => (hval_sub2 hy).2⟩
  have hbdd' : BddBelow (Subtype.val '' (Ivl a b)) := ⟨a, fun y hy => (hval_sub2 hy).1⟩
  have hiInf : sInf (Set.Icc a b) ≤ sInf (Subtype.val '' (Ivl a b)) :=
    csInf_le_csInf bddBelow_Icc ⟨_, hval_sub1 hne.some_mem⟩ hval_sub2
  have hiInf2 : sInf (Subtype.val '' (Ivl a b)) ≤ sInf (Set.Ioo a b) :=
    csInf_le_csInf hbdd' hne hval_sub1
  have hiSup : sSup (Set.Ioo a b) ≤ sSup (Subtype.val '' (Ivl a b)) :=
    csSup_le_csSup hbdd hne hval_sub1
  have hiSup2 : sSup (Subtype.val '' (Ivl a b)) ≤ sSup (Set.Icc a b) :=
    csSup_le_csSup bddAbove_Icc ⟨_, hval_sub1 hne.some_mem⟩ hval_sub2
  rw [csInf_Icc hab.le] at hiInf
  rw [csInf_Ioo hab] at hiInf2
  rw [csSup_Ioo hab] at hiSup
  rw [csSup_Icc hab.le] at hiSup2
  exact ⟨le_antisymm hiInf2 hiInf, le_antisymm hiSup2 hiSup⟩

/-- Generalizes `PIvl_endpoints` to also cover the degenerate `a = b` case (where `Ivl a b` is
`∅`), giving a single uniform length formula for `0 ≤ a ≤ b ≤ 1`. -/
theorem PIvl_eq_ofReal_sub {a b : ℝ} (ha : 0 ≤ a) (hab : a ≤ b) (hb : b ≤ 1) :
    PIvl (Ivl a b) = ENNReal.ofReal (b - a) := by
  rcases hab.lt_or_eq with hlt | heq
  · have hSne : (Ivl a b).Nonempty := by
      obtain ⟨x, hx⟩ := nonempty_Ioo.mpr hlt
      have hxmem : x ∈ Set.Icc (0:ℝ) 1 := ⟨by linarith [hx.1, ha], by linarith [hx.2, hb]⟩
      exact ⟨⟨x, hxmem⟩, ⟨hx.1, hx.2.le⟩⟩
    have hne : Ivl a b ≠ ∅ := hSne.ne_empty
    obtain ⟨hi, hs⟩ := PIvl_endpoints ha hlt hb
    rw [PIvl, if_neg hne, hi, hs]
  · subst heq
    have : Ivl a a = ∅ := by
      ext x
      simp [Ivl, Set.mem_Ioc]
    rw [this, PIvl]; simp

private theorem real_telescoping (e : ℕ → ℝ) (k : ℕ) :
    ∑ i ∈ Finset.range k, (e (i+1) - e i) = e k - e 0 := by
  induction k with
  | zero => simp
  | succ n ih => rw [Finset.sum_range_succ, ih]; ring

/-- **Finite superadditivity, shown-proof case (Proposition 2.4.2 / slide "Application of
Extension Theorem: Uniform Measure on [0,1], continued"):** for disjoint intervals forming a
chain `a₀=e(0)≤e(1)=a₁≤b₁=e(2)≤⋯≤e(k)=b₀`, the sum of lengths telescopes to the length of the
whole, exactly matching the book's own displayed computation `∑ P(Iⱼ) = ∑(bⱼ-aⱼ) = b_k - a_1 =
b_0 - a_0 = P(I_0)`. The book's *reordering* claim ("The assumptions imply that by re-ordering,
we can ensure that...") is asserted without proof there too — this lemma takes the chain as
already given, matching that level of rigor exactly. -/
theorem PIvl_telescoping_chain {k : ℕ} (e : ℕ → ℝ) (he0 : 0 ≤ e 0)
    (hemono : Monotone e) (hek : e k ≤ 1) :
    PIvl (Ivl (e 0) (e k)) = ∑ i ∈ Finset.range k, PIvl (Ivl (e i) (e (i+1))) := by
  rw [PIvl_eq_ofReal_sub he0 (hemono (Nat.zero_le k)) hek]
  have hterm : ∀ i ∈ Finset.range k,
      PIvl (Ivl (e i) (e (i+1))) = ENNReal.ofReal (e (i+1) - e i) := by
    intro i hi
    have hik : i + 1 ≤ k := Finset.mem_range.mp hi
    exact PIvl_eq_ofReal_sub (he0.trans (hemono (Nat.zero_le i))) (hemono (Nat.le_succ i))
      ((hemono hik).trans hek)
  rw [Finset.sum_congr rfl hterm,
    ← ENNReal.ofReal_sum_of_nonneg (fun i _ => by
      have := hemono (Nat.le_succ i); linarith),
    real_telescoping e k]

end UniformMeasure

/-! ## Phase 6: tossing infinitely many coins

The slide's own treatment here is deliberately light — "we can verify that `P` satisfies the
variation of extension theorem" is asserted with no derivation shown, and the related product-
measure section explicitly defers its own countable-additivity verification ("We will show
that `P(A×B)` is countably additive later"). Per the plan's governing instruction, un-shown
proofs aren't re-derived here; this section states the semialgebra/content definitions and the
few facts that *are* directly, trivially computable from them. -/

namespace CoinTossing

/-- The sample space of tossing a fair coin infinitely many times,
$`\Omega = \{(r_1, r_2, \ldots) : r_i \in \{0,1\}\}`. -/
abbrev CoinΩ := ℕ → Bool

/-- The cylinder set $`A_{a_1\ldots a_n}`: all infinite sequences whose first `a.length` tosses
match the finite list `a` exactly. -/
def Cyl (a : List Bool) : Set CoinΩ := {ω | ∀ i, (h : i < a.length) → ω i = a.getD i false}

/-- $`\mathbf{P}(A_{a_1\ldots a_n}) = 1/2^n`, from the slide. -/
noncomputable def coinP (a : List Bool) : ℝ≥0∞ := (2 : ℝ≥0∞)⁻¹ ^ a.length

/-- The semialgebra $`\mathcal{J}`: all cylinder sets, together with `∅` (which is *not*
itself a cylinder set — see `Cyl_nonempty` below — hence must be added separately, exactly as
the slide's $`\cup \{\emptyset, \Omega\}` does). -/
def JCoin : Set (Set CoinΩ) := {∅} ∪ {S | ∃ a, S = Cyl a}

theorem Cyl_nil : Cyl [] = Set.univ := by
  ext ω
  simp [Cyl]

theorem coinP_nil : coinP [] = 1 := by simp [coinP]

/-- Every cylinder set is nonempty: any finite prefix constraint can always be extended to a
full infinite sequence (e.g. by padding with `false`). This is why $`\mathcal{J}` must add `∅`
as a separate element rather than getting it for free from some `A_a`. -/
theorem Cyl_nonempty (a : List Bool) : (Cyl a).Nonempty :=
  ⟨fun i => a.getD i false, fun i _ => rfl⟩

theorem JCoin_empty_mem : (∅ : Set CoinΩ) ∈ JCoin := Or.inl rfl

theorem JCoin_univ_mem : (Set.univ : Set CoinΩ) ∈ JCoin := Or.inr ⟨[], Cyl_nil.symm⟩

end CoinTossing
