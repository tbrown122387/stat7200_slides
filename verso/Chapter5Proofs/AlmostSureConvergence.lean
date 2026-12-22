import Mathlib.MeasureTheory.Order.Group.Lattice
import Chapter3Proofs

open MeasureTheory Set Filter
open scoped ENNReal Topology Classical

variable {Ω : Type*} [MeasurableSpace Ω]

/-! ## Almost Sure Convergence (slide "Almost Sure Convergence")

`{Zₙ}` converges to `Z` almost surely, i.e. with probability 1, if `𝐏({ω : limₙ Zₙ(ω) = Z(ω)}) =
1`, written `𝐏(Zₙ→Z)=1`. -/

/-- **Almost sure convergence** (slide "Almost Sure Convergence"): `𝐏(Zₙ→L)=1`. -/
def ConvergesAS (Z : ℕ → Ω → ℝ) (L : Ω → ℝ) (P : Measure Ω) : Prop :=
  P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} = 1

/-! ## Almost Sure Convergence: A Lemma (Lemma 5.2.1)

Two small building blocks first: the standard `ε`-`N` characterization of a real sequence limit
(specialized to `ε = 1/(k+1)`, `k : ℕ`, which is enough since those `ε`'s are cofinal in `(0,∞)`),
and the membership characterizations of `liminf`/`limsup` of a set-sequence via
`Chapter3Proofs`'s own `liminf_eq_iUnion_iInter`/`limsup_eq_iInter_iUnion`. -/

/-- `zₙ → l` iff for every `k`, eventually `|zₙ - l| < 1/(k+1)` (the `1/(k+1)`'s are cofinal in
the positive reals, so this is an equivalent, countable restatement of the usual `ε`-`N`
definition). -/
theorem tendsto_iff_forall_eventually_lt (z : ℕ → ℝ) (l : ℝ) :
    Tendsto z atTop (𝓝 l) ↔ ∀ k : ℕ, ∀ᶠ n in atTop, |z n - l| < 1 / (k + 1 : ℝ) := by
  rw [Metric.tendsto_atTop]
  constructor
  · intro h k
    obtain ⟨N, hN⟩ := h (1 / (k + 1 : ℝ)) (by positivity)
    exact eventually_atTop.mpr ⟨N, fun n hn => by simpa [Real.dist_eq] using hN n hn⟩
  · intro h ε hε
    obtain ⟨k, hk⟩ := exists_nat_gt (1 / ε)
    have hklt : (1 : ℝ) / ε < (k : ℝ) + 1 := hk.trans (lt_add_one _)
    have hkpos : (0 : ℝ) < (k : ℝ) + 1 := by positivity
    have h1 : (1 : ℝ) < ((k : ℝ) + 1) * ε := (div_lt_iff₀ hε).mp hklt
    have hεk : 1 / ((k : ℝ) + 1) < ε := by
      rw [div_lt_iff₀ hkpos, mul_comm]
      exact h1
    obtain ⟨N, hN⟩ := eventually_atTop.mp (h k)
    exact ⟨N, fun n hn => by simpa [Real.dist_eq] using (hN n hn).trans hεk⟩

/-- `ω ∈ liminf S atTop` iff `ω ∈ S n` eventually, via `Chapter3Proofs`'s
`liminf_eq_iUnion_iInter`. -/
theorem mem_liminf_iff_eventually (S : ℕ → Set Ω) (ω : Ω) :
    ω ∈ liminf S atTop ↔ ∀ᶠ n in atTop, ω ∈ S n := by
  rw [liminf_eq_iUnion_iInter]
  simp only [mem_iUnion, mem_iInter, eventually_atTop]

/-- `ω ∈ limsup S atTop` iff `ω ∈ S n` frequently, via `Chapter3Proofs`'s
`limsup_eq_iInter_iUnion`. -/
theorem mem_limsup_iff_frequently (S : ℕ → Set Ω) (ω : Ω) :
    ω ∈ limsup S atTop ↔ ∃ᶠ n in atTop, ω ∈ S n := by
  rw [limsup_eq_iInter_iUnion, frequently_atTop]
  simp only [mem_iInter, mem_iUnion, exists_prop]

/-- Pointwise convergence of `{Zₙ}` to `L`, written as a countable intersection of `liminf`'s of
the tail events `{|Zₙ-L| < 1/(k+1)}` — this is exactly what makes the convergence set measurable
below, and is the bridge between `ConvergesAS` and the `limsup`-based criterion of Lemma 5.2.1. -/
theorem convergesSet_eq (Z : ℕ → Ω → ℝ) (L : Ω → ℝ) :
    {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} =
      ⋂ k : ℕ, liminf (fun n => {ω | |Z n ω - L ω| < 1 / (k + 1 : ℝ)}) atTop := by
  ext ω
  simp only [mem_setOf_eq, mem_iInter]
  rw [tendsto_iff_forall_eventually_lt]
  refine forall_congr' fun k => ?_
  rw [mem_liminf_iff_eventually]
  simp only [mem_setOf_eq]

/-- **Lemma 5.2.1.** `{Zₙ}` converges to `L` almost surely iff, for every `ε>0`,
`𝐏(|Zₙ-L|≥ε \text{ i.o.})=0` (the book's `limsup` is spelled out as `limsup (fun n => {ω | ε ≤
|Z n ω - L ω|}) atTop`). -/
theorem lemma_5_2_1 {Z : ℕ → Ω → ℝ} (hZm : ∀ n, Measurable (Z n)) {L : Ω → ℝ}
    (hLm : Measurable L) (P : Measure Ω) [IsProbabilityMeasure P] :
    ConvergesAS Z L P ↔
      ∀ ε > 0, P (limsup (fun n => {ω | ε ≤ |Z n ω - L ω|}) atTop) = 0 := by
  have hLmeas : ∀ (c : ℝ) (n : ℕ), MeasurableSet {ω : Ω | |Z n ω - L ω| < c} :=
    fun c n => measurableSet_lt ((hZm n).sub hLm).abs measurable_const
  have hBmeas : ∀ k : ℕ,
      MeasurableSet (liminf (fun n => {ω : Ω | |Z n ω - L ω| < 1 / (k + 1 : ℝ)}) atTop) := by
    intro k
    rw [liminf_eq_iUnion_iInter]
    exact MeasurableSet.iUnion fun n =>
      MeasurableSet.iInter fun i => MeasurableSet.iInter fun _ => hLmeas _ i
  have hAmeas : MeasurableSet {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} := by
    rw [convergesSet_eq]
    exact MeasurableSet.iInter fun k => hBmeas k
  have hcompl : ∀ k : ℕ,
      (liminf (fun n => {ω : Ω | |Z n ω - L ω| < 1 / (k + 1 : ℝ)}) atTop)ᶜ =
        limsup (fun n => {ω : Ω | (1 / (k + 1 : ℝ)) ≤ |Z n ω - L ω|}) atTop := by
    intro k
    rw [liminf_eq_iUnion_iInter, limsup_eq_iInter_iUnion]
    ext ω
    simp only [compl_iInter, compl_iUnion, mem_iInter, mem_iUnion, mem_compl_iff, mem_setOf_eq,
      not_lt]
  constructor
  · intro hconv ε hε
    have hconv' : P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} = 1 := hconv
    have hsub : limsup (fun n => {ω : Ω | ε ≤ |Z n ω - L ω|}) atTop ⊆
        {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))}ᶜ := by
      intro ω hω hωtendsto
      have hfreq : ∃ᶠ n in atTop, ε ≤ |Z n ω - L ω| := (mem_limsup_iff_frequently _ ω).mp hω
      simp only [mem_setOf_eq] at hωtendsto
      rw [Metric.tendsto_atTop] at hωtendsto
      obtain ⟨N, hN⟩ := hωtendsto ε hε
      rw [frequently_atTop] at hfreq
      obtain ⟨n, hnN, hn⟩ := hfreq N
      have hlt := hN n hnN
      rw [Real.dist_eq] at hlt
      linarith
    have hle : P (limsup (fun n => {ω : Ω | ε ≤ |Z n ω - L ω|}) atTop) ≤ 0 := by
      calc P (limsup (fun n => {ω : Ω | ε ≤ |Z n ω - L ω|}) atTop)
          ≤ P ({ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))}ᶜ) := measure_mono hsub
        _ = 1 - P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} :=
            prob_compl_eq_one_sub hAmeas
        _ = 1 - 1 := by rw [hconv']
        _ = 0 := by norm_num
    exact le_antisymm hle zero_le
  · intro hyp
    show P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} = 1
    have hAcompl : {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))}ᶜ =
        ⋃ k : ℕ, limsup (fun n => {ω : Ω | (1 / (k + 1 : ℝ)) ≤ |Z n ω - L ω|}) atTop := by
      rw [convergesSet_eq, compl_iInter]
      exact iUnion_congr hcompl
    have hallzero :
        (fun k : ℕ => P (limsup (fun n => {ω : Ω | (1 / (k + 1 : ℝ)) ≤ |Z n ω - L ω|}) atTop)) =
          fun _ => 0 :=
      funext fun k => hyp (1 / (k + 1 : ℝ)) (by positivity)
    have hsum0 :
        ∑' k : ℕ, P (limsup (fun n => {ω : Ω | (1 / (k + 1 : ℝ)) ≤ |Z n ω - L ω|}) atTop) = 0 := by
      rw [hallzero]; exact tsum_zero
    have hle :=
      measure_iUnion_le (μ := P) fun k : ℕ =>
        limsup (fun n => {ω : Ω | (1 / (k + 1 : ℝ)) ≤ |Z n ω - L ω|}) atTop
    have hzero : P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))}ᶜ = 0 := by
      rw [hAcompl]
      exact le_antisymm (hsum0 ▸ hle) zero_le
    have heq : P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))}ᶜ =
        1 - P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} := prob_compl_eq_one_sub hAmeas
    rw [hzero] at heq
    have hle1 : (1 : ℝ≥0∞) ≤ P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} :=
      tsub_eq_zero_iff_le.mp heq.symm
    exact le_antisymm prob_le_one hle1

/-! ## Almost Sure Convergence and Borel-Cantelli Lemma -/

/-- **Almost sure convergence from summable tail probabilities** (slide "Almost Sure Convergence
and Borel-Cantelli Lemma"): if `∑ₙ 𝐏(|Zₙ-L|≥ε) < ∞` for every `ε>0`, then `{Zₙ}` converges to `L`
almost surely. Combines `Chapter3Proofs.borel_cantelli_one` with the converse direction of
`lemma_5_2_1`. -/
theorem converges_as_of_summable {Z : ℕ → Ω → ℝ} (hZm : ∀ n, Measurable (Z n)) {L : Ω → ℝ}
    (hLm : Measurable L) (P : Measure Ω) [IsProbabilityMeasure P]
    (hsum : ∀ ε > 0, ∑' n, P {ω | ε ≤ |Z n ω - L ω|} ≠ ⊤) :
    ConvergesAS Z L P :=
  (lemma_5_2_1 hZm hLm P).mpr fun ε hε => borel_cantelli_one P (hsum ε hε)
