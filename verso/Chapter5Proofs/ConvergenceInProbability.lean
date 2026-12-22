import Chapter5Proofs.AlmostSureConvergence

open MeasureTheory Set Filter
open scoped ENNReal Topology Classical

variable {Ω : Type*} [MeasurableSpace Ω]

/-! ## Convergence in Probability (slide "Convergence in Probability")

`{Zₙ}` converges to `Z` in probability if, for every `ε > 0`, `𝐏(|Zₙ-Z|≥ε) → 0` as `n → ∞`. -/

/-- **Convergence in probability** (slide "Convergence in Probability"). -/
def ConvergesInProb (Z : ℕ → Ω → ℝ) (L : Ω → ℝ) (P : Measure Ω) : Prop :=
  ∀ ε > 0, Tendsto (fun n => P {ω | ε ≤ |Z n ω - L ω|}) atTop (𝓝 0)

/-- **Almost sure convergence implies convergence in probability** (slide "Convergence in
Probability", the `Proposition`). Follows the book's own sandwich argument: `Lemma 5.2.1` gives
`𝐏(limsup{|Zₙ-L|≥ε}) = 0`; `Chapter3Proofs.prop_3_4_1_limsup` (the Fatou-type bound
`limsupₙ 𝐏(Aₙ) ≤ 𝐏(limsupₙ Aₙ)`) then forces `limsupₙ 𝐏(|Zₙ-L|≥ε) ≤ 0`; combined with the
trivial `0 ≤ liminfₙ 𝐏(|Zₙ-L|≥ε)`, Mathlib's `tendsto_of_le_liminf_of_limsup_le` (a generic
order-topology squeeze fact, not specific to probability) gives the limit `0` directly. -/
theorem as_implies_inProb {Z : ℕ → Ω → ℝ} (hZm : ∀ n, Measurable (Z n)) {L : Ω → ℝ}
    (hLm : Measurable L) (P : Measure Ω) [IsProbabilityMeasure P] (hAS : ConvergesAS Z L P) :
    ConvergesInProb Z L P := by
  intro ε hε
  have hAmeas : ∀ n, MeasurableSet {ω | ε ≤ |Z n ω - L ω|} := fun n =>
    measurableSet_le measurable_const ((hZm n).sub hLm).abs
  have hlimsup0 : P (limsup (fun n => {ω | ε ≤ |Z n ω - L ω|}) atTop) = 0 :=
    (lemma_5_2_1 hZm hLm P).mp hAS ε hε
  have hle : limsup (fun n => P {ω | ε ≤ |Z n ω - L ω|}) atTop ≤
      P (limsup (fun n => {ω | ε ≤ |Z n ω - L ω|}) atTop) :=
    prop_3_4_1_limsup P hAmeas
  rw [hlimsup0] at hle
  exact tendsto_of_le_liminf_of_limsup_le zero_le hle
