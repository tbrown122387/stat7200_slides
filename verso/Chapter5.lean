-- Don't use a module for the slides yet: a missing `import all` leads to docstrings
-- not showing up in hovers.

import VersoSlides

open VersoSlides

#doc (Slides) "STAT 7200 — Chapter 5: Inequalities and Convergence" =>

# STAT 7200

Chapter 5: Inequalities and Convergence

Taylor R. Brown

# Source

Based on Jeffrey Rosenthal, *A First Look at Rigorous Probability Theory*, Sections 5.1–5.4.

# Markov's Inequality
%%%
vertical := true
%%%

:::frame
*Theorem (Markov's Inequality).* For a non-negative random variable $`X`, if $`\alpha > 0`, then $`\BP(X \geq \alpha) \leq \BE(X) / \alpha`.
:::

- *Proof.* Let $`A = \{\omega: X(\omega) \geq \alpha \}`. Then we have $`X \geq \alpha \BI_{A}`. By the order-preserving property of expectation, Markov's inequality follows immediately.

## Markov's Inequality

- Despite its simplicity, Markov's inequality can be quite useful in practice. For example, applying it to $`f(X) = (X - \BE(X))^2` gives us Chebychev's inequality (next slide).

## Markov's Inequality: formalization note

*Formalization note:* `markov_inequality` (`Chapter5Proofs/Inequalities.lean`) formalizes exactly the book's own proof: the indicator-scaled function `fun ω => if ω ∈ A then α else 0` is shown to be a simple RV dominated by `X`, its `NNExp` computed as `α * (P A).toReal` via `Chapter4Proofs.lean`'s `simpleExp_eq_sum'`, and `nnExp_mono` gives the order-preserving step directly — no Mathlib probability citation needed.

# Chebyshev's Inequality
%%%
vertical := true
%%%

:::frame
*Corollary (Chebychev's Inequality).* For any random variable $`Y` with finite variance, for $`\alpha \geq 0`, we have $`\BP(|Y - \mu_Y| \geq \alpha) \leq \BV(Y) / \alpha^2`.
:::

- *Proof.* Let $`A = \{\omega: |Y(\omega) - \mu_Y| \geq \alpha \}`. Then $`|Y - \mu_Y| \geq \alpha \BI_{A}`, so applying Markov's inequality to $`(Y-\mu_Y)^2` with threshold $`\alpha^2` and rewriting the event gives the result.

## Chebyshev's Inequality: formalization note

*Formalization note:* `chebyshev_inequality` applies `markov_inequality` to `Z := fun ω => (Y ω - Exp Y P) ^ 2`, then rewrites `{α² ≤ Z}` as `{α ≤ |Y - E(Y)|}` pointwise (a short real-algebra fact, since `α ≥ 0`). `Variance` is defined here (not in Chapter 4) as `Exp (fun ω => (X ω - Exp X P) ^ 2) P`, since Chapter 4 never needed it.

# The Cauchy-Schwarz Inequality
%%%
vertical := true
%%%

:::frame
*Theorem (Cauchy-Schwarz Inequality).* For random variables $`X, Y` such that $`\BE(X^2)<\infty, \BE(Y^2)<\infty`, we have $`\BE(|XY|) \leq \sqrt{\BE(X^2)\BE(Y^2)}`.
:::

## The Cauchy-Schwarz Inequality

- *Proof.*
  $`0 \le \BE\left[ \left( \frac{|X| }{\sqrt{ \BE[X^2] }} - \frac{|Y| }{\sqrt{ \BE[Y^2] }} \right)^2 \right]
  = 1 + 1 -2 \frac{\BE(|YX|) }{\sqrt{\BE(X^2)}\sqrt{\BE(Y^2)} }
  = 2\left[1 - \frac{\BE(|YX|) }{\sqrt{\BE(X^2) \BE(Y^2)} }\right]`

## The Cauchy-Schwarz Inequality: special cases

- Special case 1: correlation must always be between $`-1` and $`1`. For r.v.s $`X` and $`Y` with finite variances, $`\mathbf{Cov} (X, Y)= \BE((X-\BE X)(Y-\BE Y ))`. Then $`|\mathbf{Cov} (X, Y)|\leq \BE(|X-\BE X||Y-\BE Y|)\leq \sqrt{\BV(X)\BV(Y)}`, and $`|\mathbf{Corr} (X,Y)|\leq 1.`

- Special case 2: the Cramér-Rao inequality. For estimator $`\hat{\theta}` and score function $`U`. $`\BE[U] = 0` and $`\BV\left[ U\right] = I(\theta)`.

## The Cauchy-Schwarz Inequality: a sharper note

- Note: some resources define the CS inequality as $`|\BE(XY)| \leq \sqrt{\BE(X^2)\BE(Y^2)}`, but this isn't as tight, and we can prove it by using this CS inequality and Jensen's together.

## The Cauchy-Schwarz Inequality: formalization note

*Formalization note:* `cauchy_schwarz_inequality` formalizes the book's displayed computation directly — pointwise AM-GM (`|XY| ≤ (X²+Y²)/2`) gives finiteness of `E|XY|`, then expanding `0 ≤ E[(U-V)²]` for `U := |X|/√(EX²)`, `V := |Y|/√(EY²)` via `Chapter4Proofs.lean`'s linearity (`exp_add`/`exp_const_mul`) gives the result.

## The Cauchy-Schwarz Inequality: formalization note (continued)

- We add explicit `0 < E(X²)`, `0 < E(Y²)` hypotheses (ruling out the degenerate a.e.-zero case, which would otherwise divide by `√0`) — a minor strengthening of the book's hypotheses, in the same spirit as Chapter 4's own restriction of `HasFiniteExp` to "both parts finite" rather than "at least one."

- The two "Special case" corollaries and the Cramér-Rao remark above are left as slide-only commentary, not formalized, matching how earlier chapters leave illustrative remarks unformalized.

# Jensen's Inequality
%%%
vertical := true
%%%

:::frame
*Theorem (Jensen's Inequality).* For random variable $`X` with finite mean, and a convex function $`\phi: \mathbf{R}\rightarrow \mathbf{R}`, we have $`\BE(\phi(X)) \geq \phi(\BE (X))`.
:::

## Jensen's Inequality: convexity

- *Convex Function*: $`\phi(x)` is convex if for any $`x, y\in \mathbf{R}` and $`0<t<1`, $`t\phi(x)+(1-t) \phi(y) \geq \phi(tx+(1-t)y)`. For instance, $`x^2, |x|, e^x` are all examples of convex functions.

## Jensen's Inequality: the supporting line

- One key property of a convex function is that given any point $`(x_0, \phi(x_0))`, you may find a straight line $`g(x)=a+bx` that is below $`\phi(x)` and also passes through $`(x_0, \phi(x_0))` (usually the tangent at $`x_0` if the derivative of $`\phi(x)` exists there). That is, $`g(x)\leq \phi(x)` and $`g(x_0)=\phi(x_0)=a+bx_0`.

## Jensen's Inequality: proof

- *Proof:* Apply the above property at $`x_0=\BE(X)`, then $`\BE(\phi(X))\geq \BE(g(X))=a+b \BE(X)=g(\BE(X))=\phi (\BE(X))`.

## Jensen's Inequality: formalization note (the tangent line)

*Formalization note:* `jensens_inequality` constructs the supporting line exactly as the book describes — `c := derivWithin φ (Ioi x0) x0` (the right derivative of `φ` at `x0 := E(X)`), `g y := φ(x0) + c*(y-x0)` — and proves `g ≤ φ` everywhere via Mathlib's raw one-sided-derivative/slope comparisons (`ConvexOn.rightDeriv_le_slope_of_mem_interior`, `.slope_le_leftDeriv_of_mem_interior`, `.leftDeriv_le_rightDeriv_of_mem_interior`), *not* differentiability — convex functions need not be differentiable everywhere (e.g. `|x|` at `0`), matching the book's own parenthetical.

## Jensen's Inequality: formalization note (why not cite Mathlib's Jensen)

- This is the only Mathlib citation in this slide's proof; it is unlike Mathlib's own packaged `ConvexOn.map_integral_le`, which goes through unrelated convex-epigraph/average-membership machinery rather than this explicit tangent-line argument, so it isn't a drop-in substitute for reproducing the book's proof here.

## Jensen's Inequality: formalization note (order preservation)

- The rest — `E(g(X)) = g(E(X)) = φ(E(X))` and the order-preserving step `E(g(X)) ≤ E(φ(X))` — uses `exp_mono`, a from-scratch proof of order preservation for general (not necessarily nonnegative) finite-expectation RVs. This is the book's own *Exercise 4.3.2*, which `Chapter4Proofs.lean` explicitly left as a cited-without-proof exercise; Jensen's inequality needs it directly, so it is proved here instead.

# Almost Sure Convergence
%%%
vertical := true
%%%

- *Pointwise Convergence* Suppose we have random variables $`Z, Z_1, Z_2, \ldots` on probability triple $`(\Omega,\mathcal{F}, \BP)` such that for each $`\omega \in \Omega`, $`\lim_{n\rightarrow \infty} Z_n(\omega)= Z(\omega)`. Then we may say that $`\{Z_n\}` converges to $`Z` pointwise.

- This type of convergence is usually unnecessarily strong in probability theory. So a slightly weaker version is more popular and useful: we only require $`Z_n(\omega)` to converge to $`Z(\omega)` with probability one.

## Almost Sure Convergence: definition

- That is, $`\BP(\{\omega \in \Omega: \lim_{n\rightarrow \infty} Z_n(\omega)= Z(\omega) \})=1`.

- *Almost Sure Convergence* We say that $`\{Z_n\}` converges to $`Z` almost surely (a.s., or with probability 1) if the above condition holds, written $`\BP(Z_n\rightarrow Z)=1`.

## Almost Sure Convergence: example

- *Example* On the uniform measure over $`[0,1]`, define $`Z_n(\omega)=\BI_{[0,\frac{1}{2^n}]} (\omega)`. Then $`\lim_n Z_n(\omega)=0` for every $`\omega>0`, so $`\{Z_n\}` converges to $`0` almost surely (but not pointwise, since $`Z_n(0)=1` for all $`n`).

## Almost Sure Convergence: formalization note

*Formalization note:* `ConvergesAS` (`Chapter5Proofs/AlmostSureConvergence.lean`) formalizes `𝐏(Zₙ→Z)=1` directly as `P {ω | Tendsto (fun n => Z n ω) atTop (𝓝 (L ω))} = 1`. The worked example is left as slide-only prose, matching how earlier chapters leave illustrative computations unformalized.

# Almost Sure Convergence: Lemma 5.2.1
%%%
vertical := true
%%%

:::frame
*Lemma (5.2.1).* For r.v.s $`Z, Z_1, Z_2, \ldots` such that for each $`\varepsilon>0`, $`\BP(|Z_n-Z| \geq \varepsilon \ i.o.)=0`, then $`\BP(Z_n\rightarrow Z)=1`. The converse is also true.
:::

## Almost Sure Convergence: Lemma 5.2.1 (⟸ direction)

- *Proof (⟸ direction).*
  $`P(\{ \omega : Z_n(\omega) \rightarrow Z(\omega) \} )
  = P(\cap_{\epsilon > 0} \cup_{N=1}^\infty \cap_{n \ge N} |Z_n(\omega) - Z| < \epsilon  )
  \ge P(\cap_{\epsilon \in \mathbb{Q}^+} \cup_{N=1}^\infty \cap_{n \ge N} |Z_n(\omega) - Z| < \epsilon  )`

  $`= 1 - P(\cup_{\epsilon \in \mathbb{Q}^+} \cap_{N=1}^\infty \cup_{n \ge N} |Z_n(\omega) - Z| \ge \epsilon  )
  \ge 1 - \sum_{\epsilon \in \mathbb{Q}^+} \BP(|Z_n-Z| \geq \varepsilon \  i.o.) = 1`

## Almost Sure Convergence: Lemma 5.2.1 (⟹ direction)

- *Proof (⟹ direction).* Let $`A = \{\omega : Z_n(\omega) \to Z(\omega)\}` and assume $`P(A) = 1`. Pick any $`\epsilon > 0`:

  $`\BP(|Z_n-Z| \geq \varepsilon \  i.o.)
  = 1 - \BP(|Z_n-Z| < \varepsilon \  a.a.)
  = 1 - \BP(|Z_n-Z| < \varepsilon \  a.a. \cap A)
  = 1 - \BP(A) = 0`

## Almost Sure Convergence: Lemma 5.2.1 (formalization note)

*Formalization note:* `lemma_5_2_1` proves both directions, but takes a shortcut on the harder (⟹) direction relative to the book: rather than the rational-`ε` density trick above, it shows directly that `limsup{|Zₙ-L|≥ε} ⊆ {convergence set}ᶜ` (if the gap is `≥ε` infinitely often, the sequence cannot tend to `L`), then bounds its probability via `measure_mono` and `prob_compl_eq_one_sub`.

## Almost Sure Convergence: Lemma 5.2.1 (formalization note, continued)

- Same conclusion, no detour through `ℚ`. The (⟸) direction *does* mirror the book's structure, via a countable union over the cofinal tolerance family `1/(k+1)` and `measure_iUnion_le`.

# Almost Sure Convergence and Borel-Cantelli Lemma
%%%
vertical := true
%%%

- According to the Borel-Cantelli Lemma: for a sequence of events $`A_1, A_2, \cdots`, $`\sum_n \BP(A_n) <\infty` implies $`\BP(A_n \ i.o. )=0`. Combining this with Lemma 5.2.1:

## Almost Sure Convergence and Borel-Cantelli Lemma: the corollary

:::frame
*Lemma.* For r.v.s $`Z, Z_1, Z_2, \ldots` such that for any $`\varepsilon>0`, $`\sum_n \BP(|Z_n-Z| \geq \varepsilon)<\infty`, then $`\BP(Z_n\rightarrow Z)=1`.
:::

## Almost Sure Convergence and Borel-Cantelli Lemma: example

- *Example* Let $`Z_1, Z_2, \ldots` be random variables such that $`P(Z_n=1)=\frac{1}{2^n}` and $`P(Z_n=0)=1-\frac{1}{2^n}`. Then for $`1>\varepsilon>0`, $`\BP(|Z_n|\geq \varepsilon)=\frac{1}{2^n}` and $`\sum_n \BP(|Z_n|\geq \varepsilon)=1<\infty`, so $`Z_n\rightarrow 0` almost surely.

## Almost Sure Convergence and Borel-Cantelli Lemma: a note

- *Note* The converse of this lemma is not necessarily true: consider $`Z_1, Z_2,\ldots` on $`([0,1],\mathcal{M}, \lambda)`, $`Z_n(\omega)=\BI_{[0,\frac{1}{n}]} (\omega)`.

## Almost Sure Convergence and Borel-Cantelli Lemma: formalization note

*Formalization note:* `converges_as_of_summable` combines `Chapter3Proofs.lean`'s `borel_cantelli_one` (already proved from scratch there) with the (⟸) direction of `lemma_5_2_1` above. The worked example and the "converse isn't true" remark are left as slide-only prose.

# Convergence in Probability
%%%
vertical := true
%%%

- *Convergence in Probability* For r.v.s. $`Z, Z_1, Z_2, \ldots`, $`\{Z_n\}` converges to $`Z` in probability if for all $`\varepsilon>0`, $`\BP(|Z_n-Z|\geq \varepsilon) \rightarrow 0` as $`n\rightarrow \infty`.

## Convergence in Probability: example

- *Example* Let $`Z_1, Z_2, \ldots` be random variables such that $`P(Z_n=1)=\frac{1}{2^n}` and $`P(Z_n=0)=1-\frac{1}{2^n}`. Then $`\BP(|Z_n|\geq \varepsilon)=\frac{1}{2^n}\rightarrow 0`, so $`Z_n\rightarrow 0` in probability.

## Convergence in Probability: the proposition

:::frame
*Proposition.* Almost Sure Convergence implies convergence in probability.
:::

## Convergence in Probability: proof

- *Proof.* If $`\{Z_n\}` converges to $`Z` almost surely, then for each $`\varepsilon>0`, $`\BP(\limsup_n \{|Z_n-Z| \geq \varepsilon\})=0`.

## Convergence in Probability: proof (continued)

- $`0\leq \liminf_n \BP(|Z_n-Z| \geq \varepsilon )\leq \limsup_n \BP(|Z_n-Z| \geq \varepsilon) \leq \BP(\limsup_n \{|Z_n-Z| \geq \varepsilon\})=0`.

- Thus $`\lim_n \BP(|Z_n-Z| \geq \varepsilon)=0`, so $`\{Z_n\}` converges to $`Z` in probability.

## Convergence in Probability: formalization note

*Formalization note:* `ConvergesInProb` (`Chapter5Proofs/ConvergenceInProbability.lean`) formalizes `𝐏(|Zₙ-Z|≥ε)→0` directly. `as_implies_inProb` proves exactly this sandwich: `lemma_5_2_1` gives `P(limsup{...})=0`; `Chapter3Proofs.lean`'s `prop_3_4_1_limsup` (the Fatou-type bound, already proved there from scratch) gives `limsup P(...) ≤ 0`.

## Convergence in Probability: formalization note (continued)

- Mathlib's generic order-topology squeeze `tendsto_of_le_liminf_of_limsup_le` finishes it, without needing to separately show `liminf = limsup`. The worked example is left as slide-only prose.

# Convergence in Probability and Almost Sure Convergence
%%%
vertical := true
%%%

- On the other hand, even if $`\BP(|Z_n-Z| \geq \varepsilon) \to 0`, that tells us nothing by itself about $`\BP( |Z_n-Z| \geq \varepsilon \ i.o. )`.

## Convergence in Probability and Almost Sure Convergence: a preview

- If $`\BP(|Z_n-Z| \geq \varepsilon)` goes to $`0` fast enough, $`\sum_n \BP(|Z_n-Z| \geq \varepsilon) < \infty`, and we can invoke Borel-Cantelli. If it goes to $`0` slowly, counter-examples exist:

## Convergence in Probability and Almost Sure Convergence: counterexample 1

- For $`n \in \mathbb{N}` let $`Z_n` be independent with $`\BP(Z_n = 1) = 1 - \BP(Z_n = 0) = \frac{1}{n}`.

- Pick $`1 > \epsilon > 0`. Then $`\BP(|Z_n - 0| > \epsilon) = \BP(Z_n = 1) = n^{-1} \to 0`: converges *in probability*.

## Convergence in Probability and Almost Sure Convergence: counterexample 1 (continued)

- On the other hand, $`\sum_n \BP(|Z_n - 0| > \epsilon) = \infty`, so by the second Borel-Cantelli lemma, $`\BP(|Z_n| > \epsilon \text{ i.o.} ) = 1`. It converges to $`0` almost nowhere.

## Convergence in Probability and Almost Sure Convergence: counterexample 2

- Consider the uniform measure $`([0,1],\mathcal{M}, \lambda)` and the "moving block" sequence $`Z_n = 1_{\left[\frac{k}{2^m}, \frac{k+1}{2^m} \right)}` where $`m = \floor{\log_2(n + 1)}` and $`k = n + 1 - 2^m`.

## Convergence in Probability and Almost Sure Convergence: counterexample 2 (continued)

- $`\{Z_n\}` converges to $`0` in probability (the block width $`2^{-m}\to 0`), but for every $`\omega`, the sequence $`Z_1(\omega), Z_2(\omega),\ldots` contains infinitely many $`1`s — so it does not converge almost surely anywhere.

## Convergence in Probability and Almost Sure Convergence: formalization note

*Formalization note:* both counterexamples are slide-only worked examples (not boxed Theorems), consistent with how the rest of this chapter and earlier chapters treat illustrative counterexamples — they aren't needed by anything downstream.

# Law of Large Numbers
%%%
vertical := true
%%%

:::frame
*Theorem (WLLN V1).* For a sequence of independent random variables $`X_1, X_2,\ldots` with the same mean $`\mu` and finite variance bounded by $`\sigma^2`, define $`S_n=X_1+X_2+\cdots +X_n`. Then $`S_n/n` converges to $`\mu` in probability.
:::

## Weak Law of Large Numbers Version 1: proof

- *Proof.* We need $`\lim_n \BP(|S_n/n-\mu|\geq \varepsilon)=0` for any $`\varepsilon>0`. Since $`\BE(S_n/n)=\mu`, Chebychev's inequality gives:

  $`\BP(|\tfrac{S_n}{n}-\mu|\geq \varepsilon) \leq \frac{\BV(S_n/n)}{\varepsilon^2} =\frac{\sum_{i=1}^n \BV(X_i)}{n^2 \varepsilon^2} = \frac{\sigma^2}{n\varepsilon^2}\rightarrow 0`

## Weak Law of Large Numbers Version 1: a note

- *Note* Since $`\sum_n \frac{1}{n}=\infty`, this proof does not give almost sure convergence.

## Weak Law of Large Numbers Version 1: formalization note

*Formalization note:* `wlln_v1` (`Chapter5Proofs/LLN.lean`) proves exactly this Chebyshev-based argument. The book's hypothesis is "independent"; the proof itself only ever consumes the weaker fact that the `Xᵢ` are *pairwise uncorrelated* (needed to kill the cross terms in `Var(S_n) = ∑Var(Xᵢ)`).

## Weak Law of Large Numbers Version 1: formalization note (continued)

- `Chapter4Proofs.lean` could not derive pairwise-uncorrelatedness from general independence for non-simple RVs (it hit a reproducible elaborator performance wall trying to prove `E[XY]=E[X]E[Y]` under independence beyond the simple-RV case, documented there as the chapter's one scope deviation). Rather than re-attempt that wall, `wlln_v1` hypothesizes pairwise-uncorrelatedness directly — this is in fact the standard, slightly more general "L²/Markov WLLN" hypothesis in the literature, not a weakening invented for convenience here.

# Strong Law of Large Numbers Version 1
%%%
vertical := true
%%%

:::frame
*Theorem (SLLN V1).* For a sequence of independent random variables $`X_1, X_2,\ldots` with the same mean $`\mu` and bounded finite fourth central moments ($`\BE(X_i-\mu)^4\leq a < \infty)`, define $`S_n=X_1+X_2+\cdots +X_n`. Then $`S_n/n` converges to $`\mu` almost surely.
:::

## Strong Law of Large Numbers V1: proof

- *Proof.* WLOG $`\mu=0` (else set $`X'_i=X_i-\mu`). We show $`\sum_n \BP(|S_n/n|\geq \varepsilon)<\infty` and invoke Borel-Cantelli:

  $`\BP(|\tfrac{S_n}{n}|\geq \varepsilon)= \BP(S_n^4 \geq n^4 \varepsilon^4)  \leq \frac{\BE(S_n^4)}{n^4\varepsilon^4}`

  If $`\BE(S_n^4) \leq K n^2`, then $`\sum_n \BP(|S_n/n|\geq \varepsilon)\leq K\epsilon^{-4} \sum_n \frac{1}{n^2}<\infty`.

## Strong Law of Large Numbers V1: expanding $`S_n^4`

- Expanding $`S_n^4=(X_1+\cdots+X_n)^4` gives four kinds of terms: $`X_i^4` (expectation $`\leq a`); $`X_iX_j^3`, $`X_iX_jX_k^2` (expectation $`0`, since $`\mu=0` and independence); and $`X_i^2X_j^2`.

## Strong Law of Large Numbers V1: the $`X_i^2X_j^2` term

- For $`X_i^2 X_j^2` ($`i\neq j`): since $`X^2\leq X^4+1`, $`\BE X_i^2 \leq a+1`, so $`\BE(X_i^2 X_j^2)\leq (a+1)^2` by independence.

- There are $`n` terms $`X_j^4`, and $`3n(n-1)` terms $`X_i^2X_j^2`, so $`\BE(S_n^4)\leq na+ 3n(n-1) (a+1)^2 \leq Kn^2`.

## Strong Law of Large Numbers V1: formalization note (hypotheses)

*Formalization note:* `slln_v1` states the theorem already in the mean-zero form the book itself reduces to (the book's own WLOG), and — for the same "independence ⟹ factored expectation of non-simple RVs" reason as `wlln_v1` — hypothesizes the needed vanishing cross-moments directly rather than deriving them from independence: `E[XᵢXⱼ³]=0` and `E[XᵢXⱼXₖ²]=0` for distinct indices, matching the book's own two patterns.

## Strong Law of Large Numbers V1: formalization note (a missing pattern)

- *Plus* a third pattern the book's own term-count omits — four pairwise-distinct indices, `E[XᵢXⱼXₖXₗ]=0` — which vanishes by the same independence-and-mean-zero reasoning and is genuinely needed to close the combinatorial bound.

## Strong Law of Large Numbers V1: formalization note (the 2+2 term)

- The `Xᵢ²Xⱼ²` ("2+2") term is bounded *without any* independence hypothesis at all, via a standalone AM-GM lemma `exp_sq_mul_sq_le` (`E[U²V²]≤c` from `E[U⁴],E[V⁴]≤c`) rather than `cauchy_schwarz_inequality` — simpler than both the book's own route and Cauchy-Schwarz, and it sidesteps Cauchy-Schwarz's strict-positivity side hypotheses (which would fail for a degenerate a.e.-zero `Xᵢ`). The resulting `E(S_n⁴) ≤ 3an²` bound feeds `markov_inequality` and `converges_as_of_summable` exactly as the book's displayed argument does.

# Relax the Conditions in the Law of Large Numbers
%%%
vertical := true
%%%

- Above, we required independent `Xᵢ`s with finite high-order moments.

- One way to relax this: only require the first moment to be finite — but then we need the `Xᵢ`s to be *identically distributed* (in addition to independent).

## Relax the Conditions: definitions

- *Identically Distributed:* $`\{X_{\alpha}\}_{\alpha\in I}` is identically distributed if $`\BE(f(X_{\alpha}))` is the same for all $`\alpha` and every measurable $`f` — equivalently, $`\BP(X_{\alpha}\leq x)` does not depend on $`\alpha`.

- *i.i.d.:* a collection is i.i.d. if independent *and* identically distributed.

# Strong Law of Large Numbers Version 2
%%%
vertical := true
%%%

:::frame
*Theorem (SLLN V2).* Let $`X_1, X_2,\ldots` be i.i.d. with finite mean $`\mu`. Define $`S_n=X_1+\cdots +X_n`. Then $`S_n/n` converges to $`\mu` almost surely.
:::

## Weak Law of Large Numbers Version 2

:::frame
*Corollary (WLLN V2).* Let $`X_1, X_2,\ldots` be i.i.d. with finite mean $`\mu`. Then $`S_n/n` converges to $`\mu` in probability.
:::

- WLLN V2 follows immediately from SLLN V2, since almost sure convergence implies convergence in probability.

## Strong/Weak Law of Large Numbers Version 2: formalization note (the bridge)

*Formalization note:* `slln_v2`/`wlln_v2` (`Chapter5Proofs/LLN.lean`) are proved by *citing* Mathlib's `ProbabilityTheory.strong_law_ae_real` — Etemadi's proof, built on ~872 lines of Mathlib's own `Integrable`/`IndepFun`/`IdentDistrib`/`∫` machinery.

## Strong/Weak Law of Large Numbers Version 2: formalization note (why cite)

- This is a deliberate departure from the rest of this chapter's (and chapters 1–4's) norm of proving everything from this project's own from-scratch `Exp`/`HasFiniteExp` machinery: the proof below (Parts I–VII) genuinely *is* Etemadi's truncation-and-subsequence argument, so it isn't "distinct" from how Mathlib proves it, and re-deriving ~872 lines of dense analysis through this chapter's own `Exp` framework would first require building a general "`Exp` agrees with Mathlib's `∫`" compatibility layer that doesn't exist anywhere in this codebase — out of scope here.

## Strong/Weak Law of Large Numbers Version 2: formalization note (vocabulary)

- `slln_v2`'s statement therefore uses Mathlib's own `Integrable`/`IndepFun`/`IdentDistrib`/`∫` vocabulary for its hypotheses and limit value, but still concludes with *this chapter's own* `ConvergesAS` (converting Mathlib's `∀ᵐ` statement to `P{...}=1` via `MeasureTheory.ae_iff` and a measurability argument mirroring `lemma_5_2_1`'s). `wlln_v2` is then the genuinely-from-scratch one-line corollary the book itself describes: `as_implies_inProb` applied to `slln_v2`.

## Strong Law of Large Numbers Version 2: what follows

- The rest of this section walks through the book's own proof of SLLN V2 (Parts I–VII below) as lecture content — matching exactly the argument Mathlib's cited theorem encapsulates internally, which is why it is not re-derived a second time in Lean.

# Proof of SLLN V2: Part I
%%%
vertical := true
%%%

- *Proposition 4.2.9:* if $`X \ge 0`, then $`\sum_{k=1}^{\infty} \BP(X \ge k) = \BE\floor{X}`.

  $`\sum_{k=1}^{\infty} \BP(X \ge k) = \sum_{k=1}^{\infty} \sum_{l=1}^{\infty} \BP( k + l > X \ge k+l-1)
  = \sum_{l=1}^{\infty} l \BP( \floor{X} = l) = \BE[\floor{X}]`

## Proof of SLLN V2: Part I (setup)

- First, WLOG $`X\geq 0` (else split $`X=X^+-X^-`). To prove almost sure convergence, bound $`\BP( |S_n/n-\mu|\geq \varepsilon)` via Chebychev and apply Borel-Cantelli — but Chebychev needs finite variance, so we first construct a truncated version of $`X_i`.

# Proof of SLLN V2: Part II
%%%
vertical := true
%%%

- Let $`Y_i=X_i \BI_{X_i\leq i}`. Then $`0\leq Y_i\leq i`, $`\BE(Y_i^k) \leq i^k< \infty` for any $`k`.

## Proof of SLLN V2: Part II (the truncation lemma)

:::frame
*Lemma.* Define $`T_n=Y_1+\cdots+Y_n`. If $`T_n/n` converges to $`\mu` almost surely, so does $`S_n/n`.
:::

## Proof of SLLN V2: Part II (proof)

- *Proof.* It suffices to show $`(T_n-S_n)/n \rightarrow 0` almost surely.

  $`\sum_{k=1}^{\infty} \BP(X_k\neq Y_k)=\sum_{k=1}^{\infty} \BP (X_k>k) \leq \sum_{k=1}^{\infty} \BP (X_1\geq k)\leq \BE(X_1)=\mu<\infty`

  by Proposition 4.2.9, so Borel-Cantelli gives $`\BP(X_k\neq Y_k\ i.o.)=0`, i.e. $`\BP(X_k=Y_k\ a.a)=1`.

## Proof of SLLN V2: Part II (conclusion)

- For $`\omega` with $`X_k(\omega)=Y_k(\omega)` eventually, $`(T_n(\omega)-S_n(\omega))/n \rightarrow 0`.

# Proof of SLLN V2: Part III — a subsequence trick
%%%
vertical := true
%%%

- Another trick: focus on a subsequence.

## Proof of SLLN V2: Part III (the subsequence lemma)

:::frame
*Lemma.* For $`\alpha>1`, let $`a_k=\left \lfloor{\alpha^k}\right \rfloor`. If for any $`\alpha>1`, $`T_{a_n}/a_n` converges to $`\mu` almost surely, then $`T_n/n` also converges to $`\mu` almost surely.
:::

## Proof of SLLN V2: Part III (proof)

- *Proof.* For any $`k`, find $`n` with $`a_n\leq k < a_{n+1}`:

  $`\frac{a_n}{a_{n+1}}\frac{T_{a_n}}{a_{n}}= \frac{T_{a_n}}{a_{n+1}} \leq \frac{T_{k}}{k}\leq \frac{T_{a_{n+1}}}{a_{n}} = \frac{a_{n+1}}{a_{n}}\frac{T_{a_{n+1}}}{a_{n+1}}`

## Proof of SLLN V2: Part III (conclusion)

- As $`k\rightarrow \infty`, $`a_n/a_{n+1}\rightarrow 1/\alpha` and $`a_{n+1}/a_{n}\rightarrow \alpha`, sandwiching $`T_k/k` between values that can be pushed arbitrarily close to $`\mu` by choosing $`\alpha` close to $`1`.

# Proof of SLLN V2: Part IV
%%%
vertical := true
%%%

- We now show $`T_{a_n}/a_n` converges to $`\mu` almost surely, for $`a_k=\left \lfloor{\alpha^k}\right \rfloor` ($`\alpha>1`).

## Proof of SLLN V2: Part IV (continued)

- Since $`Y_n=X_n \BI_{X_n\leq n}` and the $`X_i`s are i.i.d., $`\BE(Y_n)=\BE(X_1 \BI_{X_1\leq n} )\rightarrow \BE(X_1)=\mu` by the Monotone Convergence Theorem.

## Proof of SLLN V2: Part IV (the goal)

- So $`\BE(T_{a_n})/a_n\rightarrow \mu`, and it suffices to show $`(T_{a_n}-\BE(T_{a_n}))/a_n \rightarrow 0` almost surely — i.e., for any $`\varepsilon>0`:

  $`\sum_{n=1}^{\infty} \BP\left( \left| \frac{T_{a_n}-\BE(T_{a_n})}{a_n} \right|\geq \varepsilon\right)\leq \sum_{n=1}^{\infty}\frac{\BV(T_{a_n})}{a_n^2 \varepsilon^2}<\infty`

# Proof of SLLN V2: Part V
%%%
vertical := true
%%%

- Bound $`\BV(T_{a_n})`:

  $`\BV(T_{a_n}) =\sum_{k=1}^{a_n} \BV(Y_k) \leq \sum_{k=1}^{a_n} \BE(Y_k^2) = \sum_{k=1}^{a_n} \BE(X_1^2 \BI_{X_1\leq k}) \leq a_n \BE(X_1^2 \BI_{X_1\leq a_n} )`

## Proof of SLLN V2: Part V (continued)

- So $`\sum_{n=1}^{\infty}\frac{\BV(T_{a_n})}{a_n^2 \varepsilon^2}\leq \frac{1}{\varepsilon^2} \BE\left(X_1^2 \sum_{n=1}^{\infty} \frac{1}{a_n}  \BI_{a_n\geq X_1} \right)`

## Proof of SLLN V2: Part V (conclusion)

- We will show $`\sum_{n=1}^{\infty} \frac{1}{a_n}  \BI_{a_n\geq x} \leq \frac{2/x}{1-\alpha^{-1}}`, so that this is $`\leq \BE\left(\frac{2X_1}{1-\alpha^{-1}}\right)=\frac{2\mu}{1-\alpha^{-1}}<\infty`.

# Proof of SLLN V2: Part VI
%%%
vertical := true
%%%

- We can verify that $`a_n\geq \alpha^n/2`, then:

  $`\sum_{n=1}^{\infty} \frac{1}{a_n}\BI_{a_n\geq x} =\sum_{a_n\geq x} \frac{1}{a_n} \leq \sum_{\alpha^n \geq x} \frac{2}{\alpha^n } \le \sum_{k=0}^{\infty} \frac{2}{\alpha^{k}x } =\frac{2/x}{ 1-\alpha^{-1}}`

# Proof of SLLN V2: Part VII — Summary
%%%
vertical := true
%%%

- We first assume $`X\geq 0`, define $`Y_i=X_i \BI_{X_i\leq i}`, and for $`\alpha>1` set $`a_k=\left \lfloor{\alpha^k}\right \rfloor`.

1) $`(T_{a_n}-\BE(T_{a_n}))/a_n \rightarrow 0` almost surely (Parts IV–VI, via Borel-Cantelli).

2) $`T_{a_n}/a_n \rightarrow \mu` almost surely.

## Proof of SLLN V2: Part VII — Summary (continued)

3) $`T_{n}/n \rightarrow \mu` almost surely (the subsequence lemma, Part III).

4) $`S_{n}/n \rightarrow \mu` almost surely (the truncation lemma, Part II).

5) For general $`X`: $`\sum_{i=1}^n X_{i}^+/n \rightarrow \BE(X^+)` and $`\sum_{i=1}^n  X_{i}^-/n \rightarrow \BE(X^-)` almost surely, so $`\sum_{i=1}^nX_{i}/n \rightarrow \mu` almost surely.
