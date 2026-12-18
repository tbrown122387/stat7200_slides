-- Don't use a module for the slides yet: a missing `import all` leads to docstrings
-- not showing up in hovers.

import VersoSlides

open VersoSlides

#doc (Slides) "STAT 7200 — Chapter 4: Expected Values" =>

# STAT 7200

Chapter 4: Expected Values

Taylor R. Brown

# Source

Based on Jeffrey Rosenthal, *A First Look at Rigorous Probability Theory*, Sections 4.1–4.4.

# Expectations
%%%
vertical := true
%%%

- You are already familiar with the concept of expectation from introductory classes. Here we develop the rigorous definition of expected value.
- Roadmap: define it for *simple* random variables; define it for nonnegative random variables; define it for general random variables. Throughout, we show expectation retains the properties you know and love — linearity, order preservation.

## Expectations and Integrals

- One key idea behind the rigorous definition of an expectation: when we calculate the average of a random variable $`X`, rather than summing/integrating $`X(\omega)` over all $`\omega \in \Omega` in whatever order it comes in, we partition the sample space based on the *values* of $`X(\omega)`, grouping outcomes with similar values together.
- This is fundamentally different from standard Riemann integration from a calculus class.
- Illustration: a pile of bills worth \$1, \$5, \$1, \$5, \$100. To total it, either (1) sum in whatever order it's in: \$1+\$5+\$1+\$5+\$100 (Riemann-style), or (2) organize by value: 2 \$1 bills, 2 \$5 bills, 1 \$100 bill (Lebesgue-style).

# Expectations of Simple Random Variables
%%%
vertical := true
%%%

- Over $`(\Omega,\mathcal{F}, \BP)`, the indicator $`\BI_A` of $`A \in \mathcal{F}` has expectation $`\BE(\BI_A) = \BP(A)`.
- A random variable $`X` is *simple* if it takes finitely many values $`x_1,\ldots,x_n`, so $`X = \sum_{i=1}^n x_i \BI_{A_i}` where $`A_1,\ldots,A_n` partitions $`\Omega`.
- We define $`\BE(X) = \sum_{i=1}^n x_i \BP(A_i)`.

**Formalization note:** `IsSimpleRV` (`Chapter4Proofs.lean`) bundles measurability with "finitely many values," and `SimpleExp` is defined directly via the *canonical* partition $`\{X^{-1}\{x\}\}` rather than an arbitrary representation — a *bridge lemma* (`simpleExp_eq_sum`) shows this agrees with $`\sum x_i\BP(A_i)` for any valid representation, which is what the linearity/independence proofs below actually use.

## Property of Expectations: Linearity

:::frame
*Linearity.* For simple $`X,Y` and $`a,b\in\mathbf{R}`, $`\BE(aX+bY) = a\BE(X)+b\BE(Y)`.
:::

- *Proof.* Write $`X=\sum_i x_i\BI_{A_i}`, $`Y=\sum_j y_j \BI_{B_j}`. Since $`\{A_i\}`, $`\{B_j\}` each partition $`\Omega`, so does $`\{A_i\cap B_j\}`, and
  $`aX+bY = \sum_{i,j} (ax_i+by_j)\BI_{A_i\cap B_j}`.

## Property of Expectations: Linearity

- So
  $`\BE(aX+bY) = \sum_{i,j}(ax_i+by_j)\BP(A_i\cap B_j) = \sum_i ax_i\left[\sum_j \BP(A_i\cap B_j)\right] + \sum_j by_j\left[\sum_i \BP(A_i\cap B_j)\right]`
  $`= \sum_i ax_i \BP(A_i) + \sum_j by_j\BP(B_j) = a\BE(X)+b\BE(Y)`.

**Formalization note:** proved via the *common refinement* `refineIdx` — the finite set of value-pairs $`(x,y)` whose piece $`X^{-1}\{x\}\cap Y^{-1}\{y\}` is actually nonempty — exactly the book's $`\{A_i\cap B_j\}` grid, formalized once and reused for every "two simple RVs" proof below (order preservation, independence).

## Property of Expectations: Others

- *Consequence of linearity.* For $`X=\sum_i x_i\BI_{A_i}` where $`\{A_i\}` need *not* partition $`\Omega`, still $`\BE(X)=\sum_i x_i\BP(A_i)` (this is exactly `simpleExp_eq_sum`'s bridge-lemma statement above).
- *Order preserving.* For simple $`X,Y`, if $`X\leq Y` everywhere then $`\BE(X)\leq\BE(Y)`. *Proof:* $`X\leq Y \implies Y-X\geq 0 \implies \BE(Y-X)\geq 0 \implies \BE(X)\leq\BE(Y)`.
- *Triangle inequality.* Since $`-|X|\leq X\leq|X|`, order preservation gives $`|\BE(X)|\leq\BE(|X|)`.
- *Functions of simple RVs.* For $`X=\sum_i x_i\BI_{A_i}` and any $`f:\mathbf{R}\to\mathbf{R}`, $`f(X)=\sum_i f(x_i)\BI_{A_i}` is simple and $`\BE(f(X))=\sum_i f(x_i)\BP(A_i)`.

## Expectation and Independence

:::frame
*Expectation and Independence.* If $`X,Y` are simple and $`X\bot Y`, then $`\BE(XY)=\BE(X)\BE(Y)`.
:::

- *Proof.* Write $`X=\sum_i x_i\BI_{A_i}`, $`Y=\sum_j y_j\BI_{B_j}` with $`\{x_i\}`, $`\{y_j\}` distinct. Independence gives $`\BP(A_i\cap B_j)=\BP(A_i)\BP(B_j)`, and $`XY=\sum_{i,j}x_iy_j\BI_{A_i\cap B_j}` is simple, so
  $`\BE(XY)=\sum_{i,j}x_iy_j\BP(A_i)\BP(B_j) = \left[\sum_i x_i\BP(A_i)\right]\left[\sum_j y_j\BP(B_j)\right]=\BE(X)\BE(Y)`.

# Expectations of Non-Negative Random Variables
%%%
vertical := true
%%%

- For nonnegative $`X`, define $`\BE(X)=\sup\{\BE(Y): Y \text{ simple}, Y\leq X\}` — the supremum over simple RVs squeezed underneath $`X`.

## Expectations of Non-Negative Random Variables

- First, this doesn't contradict the simple-RV definition: if $`X` is itself simple, the sup is attained at $`Y=X`.
- Second, it still preserves order: $`X_1\leq X_2 \implies \BE(X_1)\leq\BE(X_2)`.
- Example: $`\BE[X^k]<\infty \implies \BE[X^{k-1}]<\infty` since $`x^{k-1}\leq\max(x^k,1)\leq 1+x^k`.
- The expectation may be infinite: $`X(\omega)=\sum_{n=1}^\infty 2^n \BI(2^{-n}\leq\omega<2^{-(n-1)})` on $`([0,1],\mathcal{F},\lambda)`.
- Proving linearity requires another result — the Monotone Convergence Theorem.

# The Monotone Convergence Theorem
%%%
vertical := true
%%%

:::frame
*Theorem (MCT).* If $`X_1,X_2,\ldots` are nonnegative RVs with $`\{X_n\}\nearrow X` (i.e. $`X_1\leq X_2\leq\cdots` and $`\lim_n X_n(\omega)=X(\omega)` for every $`\omega`), then $`X` is a random variable and $`\lim_n \BE(X_n)=\BE(X)`.
:::

## The Monotone Convergence Theorem

- *Proof.* For any real $`x`, $`\{X\leq x\}=\bigcap_n\{X_n\leq x\}`, so the limit is still a random variable.
- By order preservation, $`\BE[X_n]\leq\BE[X]` for all $`n`; taking the limit, $`\lim_n\BE[X_n]\leq\BE[X]` (the limit exists since the sequence is monotone, possibly $`\infty`).

## The Monotone Convergence Theorem

- For the reverse inequality: pick simple $`Y=\sum_{i=1}^m y_i\BI_{A_i}\leq X` with $`\{A_i\}` partitioning $`\Omega`, and $`\varepsilon>0`. Define $`A_{in}=\{\omega\in A_i : X_n(\omega)\geq y_i-\varepsilon\}` (not a partition) — clearly $`\{A_{in}\}\nearrow A_i` for each $`i`.
- For fixed $`n`, $`\BE[X_n]\geq \sum_i (y_i-\varepsilon)\BP(A_{in}) = \sum_i y_i\BP(A_{in}) - \varepsilon\BP\left(\bigcup_i A_{in}\right)`. Taking $`n\to\infty`: $`\lim_n\BE[X_n]\geq\sum_i y_i\BP(A_i)-\varepsilon`.
- True for every $`\varepsilon` and every simple $`Y\leq X`, hence $`\lim_n\BE[X_n]\geq\BE[X]`, giving equality.

**Formalization note:** `monotone_convergence` in `Chapter4Proofs.lean` proves exactly this $`\varepsilon`/$`A_{in}`-construction argument from scratch (not citing a packaged Mathlib MCT) — it is the chapter's centerpiece and every subsequent linearity/independence result for nonnegative and general RVs is built on top of it, matching how the book uses it.

## The Monotone Convergence Theorem: a Counterexample Without Monotonicity

- You can't always move the limit inside and outside the expectation operator when the sequence *isn't* increasing: on $`([0,1],\mathcal{F},\lambda)`, consider $`X_n(\omega) = n\cdot \BI_{(0,n^{-1})}(\omega)`. Here $`X_n(\omega)\to 0` pointwise, but $`\BE[X_n]=1` for every $`n`.

# Non-Negative RVs as a Limit of Simple RVs
%%%
vertical := true
%%%

- Given nonnegative $`X`, construct simple RVs $`\Psi_n(X)` whose expectations approach $`\BE(X)`:
  - If $`X\geq n`, set $`\Psi_n(X)=n`.
  - Otherwise divide $`[0,n)` evenly into $`n2^n` intervals: if $`k/2^n\leq X<(k+1)/2^n` for $`0\leq k\leq n2^n-1`, set $`\Psi_n(X)=k/2^n`.
- This ensures: (1) $`\Psi_n(X)` is simple (at most $`n2^n+1` values); (2) $`\Psi_n(X)\leq X`; (3) $`\{\Psi_n(X)\}` is increasing in $`n`; (4) $`\Psi_n(X)\to X` as $`n\to\infty`.

**Formalization note:** `psi` in `Chapter4Proofs.lean` is defined via `⌊X ω * 2^n⌋ / 2^n` (floor of the dyadic rescaling), matching the book's construction directly rather than the $`\geq n` truncation case split — `psi_finite`, `psi_nonneg`, `psi_le`, `psi_mono`, `psi_tendsto` establish all four properties above.

# Properties of Expectations of Non-Negative RVs
%%%
vertical := true
%%%

- Since $`\Psi_n(X)\to X`, the MCT gives $`\lim_n\BE(\Psi_n(X))=\BE(X)`. We lift the simple-RV properties up to nonnegative RVs through this limit.

:::frame
*Linearity.* For nonnegative $`X,Y` and $`a,b>0`, $`\BE(aX+bY)=a\BE(X)+b\BE(Y)`.
:::

## Properties of Expectations of Non-Negative RVs

- *Proof.* Construct $`\Psi_n(X)\to X`, $`\Psi_n(Y)\to Y`; then $`a\Psi_n(X)+b\Psi_n(Y)` is an increasing sequence converging to $`aX+bY`. By MCT:
  $`\BE(aX+bY) = \lim_n \BE(a\Psi_n(X)+b\Psi_n(Y)) = \lim_n\left[a\BE(\Psi_n(X))+b\BE(\Psi_n(Y))\right] = a\BE(X)+b\BE(Y)`.

## Expectation and Independence (Non-Negative RVs)

:::frame
*Expectation and Independence.* For nonnegative $`X\bot Y`, $`\BE(XY)=\BE(X)\BE(Y)`. ($`\Psi_n(X)` is a function of $`X`, $`\Psi_n(Y)` a function of $`Y`, so $`X\bot Y \implies \Psi_n(X)\bot\Psi_n(Y)`.)
:::

- *Proof.* $`\Psi_n(X)\Psi_n(Y)` is an increasing sequence converging to $`XY`, and $`\Psi_n(X)\bot\Psi_n(Y)` as noted above, so by MCT:
  $`\BE(XY) = \lim_n\BE(\Psi_n(X)\Psi_n(Y)) = \lim_n\left[\BE(\Psi_n(X))\BE(\Psi_n(Y))\right] = \BE(X)\BE(Y)`.

**Formalization note (scope deviation):** this independence-factoring proof for nonnegative RVs is *not* reproduced in `Chapter4Proofs.lean` — an attempt hit a reproducible Lean elaborator performance wall (term elaboration blew up past a multi-minute heartbeat limit on the nested `Ψₙ(X)Ψₙ(Y)` MCT application, independent of the mathematical content), documented in-file above `nnExp_linear`/near where it was attempted. This is the one result in the chapter's "core theorem" list left unformalized; everything built logically *on top* of it (general-RV linearity) avoids depending on it.

# Countable Linearity
%%%
vertical := true
%%%

- Finite linearity extends to countable sums: if $`X_1,X_2,\ldots\geq 0`, define $`M_n=\sum_{i=1}^n X_i`. Then
  $`\BE\left(\sum_{n=1}^\infty X_n\right) = \BE\left(\lim_n M_n\right) = \lim_n \BE(M_n) = \lim_n\sum_{i=1}^n\BE(X_i) = \sum_{n=1}^\infty \BE(X_n)`,
  the middle equality being the MCT applied to the increasing sequence $`\{M_n\}`.

**Formalization note:** `nnExp_countable_additive` in `Chapter4Proofs.lean` proves exactly this via `nnExp_partialSum` (finite linearity, by induction) plus `monotone_convergence`.

# Expectations of Arbitrary Random Variables
%%%
vertical := true
%%%

- For any RV $`X`, split $`X=X^+-X^-` where $`X^+(\omega)=\max(X(\omega),0)`, $`X^-(\omega)=\max(-X(\omega),0)`, both $`\geq 0`.
- Define $`\BE(X)=\BE(X^+)-\BE(X^-)`.

## Expectations of Arbitrary Random Variables

- This is only well-defined when at least one of $`\BE(X^+),\BE(X^-)` is finite — otherwise it's an undefined $`\infty-\infty`.
- *Order preserving* (Exercise 4.3.2) and *Independence and Expectation* (Exercise 4.3.4) continue to hold for arbitrary RVs with well-defined/finite expectation, respectively — the book states both as exercises without proof.

**Formalization note:** `HasFiniteExp` (`Chapter4Proofs.lean`) takes the stronger "both $`\BE(X^+),\BE(X^-)` finite" case rather than "at least one," matching the book's own subsequent restriction — every theorem it actually proves beyond this point (Linearity, both halves) already assumes finite expectation on both sides. Order Preservation and Independence-and-Expectation for arbitrary RVs are left as the book's own cited-without-proof exercises, consistent with that scope.

# Properties of Expectation: Finite Linearity
%%%
vertical := true
%%%

:::frame
*Linearity.* $`\BE(X+Y)=\BE(X)+\BE(Y)` for any RVs $`X,Y` with finite expectation.
:::

- *Proof.* $`X+Y = (X+Y)^+-(X+Y)^- = X^+-X^-+Y^+-Y^-`. Rearranging: $`(X+Y)^+ + X^- + Y^- = (X+Y)^- + X^+ + Y^+`.
- By linearity for nonnegative RVs: $`\BE[(X+Y)^+]+\BE[X^-]+\BE[Y^-] = \BE[(X+Y)^-]+\BE[X^+]+\BE[Y^+]`. Rearranging gives the result.

**Formalization note:** `exp_add` in `Chapter4Proofs.lean` proves exactly this rearrangement identity (`hptwise`/`hfuneq`), then applies `nnExp_linear` twice per side (matching the book's own "linearity of nonnegative RVs" citation) before rearranging in `ℝ` via `toReal`.

# Properties of Expectation: Linearity
%%%
vertical := true
%%%

- For RVs with finite expectation $`X,Y` and reals $`a,b`: $`\BE[aX+bY]=a\BE[X]+b\BE[Y]`.
- From Finite Linearity above, $`\BE[aX+bY]=\BE[aX]+\BE[bY]`, so it suffices to show constants pull out of the expectation.

## Properties of Expectation: Linearity

- WLOG $`a<0`: $`\BE[aX] = \BE[(aX)^+]-\BE[(aX)^-] = \BE[(-a)X^-]-\BE[(-a)X^+] = (-a)\BE[X^-]-(-a)\BE[X^+] = a(\BE[X^+]-\BE[X^-]) = a\BE[X]`. (Linearity on nonnegative RVs is only available with *positive* coefficients, hence the sign-swap trick here.)

**Formalization note:** `exp_const_mul` in `Chapter4Proofs.lean` case-splits on $`c\geq0` vs. $`c\leq0` (rather than WLOG-ing straight to $`a<0`, since Lean needs both branches discharged explicitly), using the pointwise identities `posPart_const_mul_nonneg`/`negPart_const_mul_nonneg` (for $`c\geq0`, scaling commutes with $`{}^+,{}^-` directly) and `posPart_const_mul_nonpos`/`negPart_const_mul_nonpos` (for $`c\leq0`, scaling by $`c` is the same as scaling by $`-c\geq0` after swapping $`{}^+\leftrightarrow{}^-` — the book's own "sign-swap" idea, made pointwise-explicit via `Monotone.map_max`).

# Expectations and Integrals
%%%
vertical := true
%%%

- Our definition of $`\BE(X)` is also called the *Lebesgue integral*, denoted $`\BE(X)=\int_\Omega X(\omega)\,\BP(d\omega)`.
- On $`\mathbf{R}`, the Lebesgue integral generalizes the usual Riemann integral — this is why discrete RVs' expectations are sums against a pmf, and continuous RVs' expectations are Riemann integrals against a pdf.
- There are RVs that are Lebesgue integrable but not Riemann integrable.

## Two Review Facts Needed First

- *Remark 4.2.3:* expected values are unchanged by modifying $`X` on a probability-$`0` set, so $`\lim_n\BE[X_n]=\BE[X]` still holds if $`\{X_n\}\nearrow X` only *almost surely*.
- *Proof:* let $`A=\{\omega : \{X_n(\omega)\}\nearrow X(\omega)\}`. Standard MCT gives $`\lim_n\BE[X_n\BI_A]=\BE[X\BI_A]`, and $`\lim_n\BE[X_n] = \lim_n\BE[X_n\BI_A]+\lim_n\BE[X_n\BI_{A^c}] = \BE[X\BI_A]+0=\BE[X]`.

## Two Review Facts Needed First

- *Remark 3.1.9:* if $`(\Omega,\mathcal{F},\BP)` is complete and $`Y:\Omega\to\mathbf{R}` satisfies $`\BP(X=Y)=1` for some RV $`X`, then $`Y` is also a random variable.
- *Proof:* the only set guaranteed measurable is $`\{Y=X\}`. For arbitrary $`A\in\mathcal{F}`: $`\{Y\in A\} = \{Y=X, X\in A\}\cup\{Y\in A, Y\neq X\}`. The second piece is a subset of $`\{X\neq Y\}` (measure $`0`, hence measurable by completeness); the first is an intersection of two measurable sets. So $`\{Y\in A\}` is measurable.

**Formalization note (scope deviation):** neither review fact nor the Riemann-integral connection below is formalized in `Chapter4Proofs.lean` — they're genuinely new topics (completeness of measure spaces, classical Riemann integration theory) rather than consequences of the expectation machinery already built, and are left as the book's own remarks, matching how chapters 2–3 left certain cited-without-proof exercises as slide-only text.

# Expectations and Riemann Integrals
%%%
vertical := true
%%%

- Let $`X(t)` be Riemann integrable on $`[0,1]`. We show $`X` is a random variable over the uniform (Lebesgue) measure on $`\Omega=[0,1]`, with $`\BE(X)=\int_0^1 X(t)\,dt`.
- Recall: for a partition $`\mathbf{s}=(s_0,\ldots,s_n)` of $`[0,1]`, define step functions $`L_\mathbf{s}(t)=\inf_{s_{i-1}\leq t\leq s_i} X(t)`, $`U_\mathbf{s}(t)=\sup_{s_{i-1}\leq t\leq s_i}X(t)` for $`s_{i-1}\leq t<s_i`; then $`L_\mathbf{s}\leq X\leq U_\mathbf{s}`.

## Expectations and Riemann Integrals

- Lower/upper integrals: $`L=\sup_\mathbf{s}\left\{\sum_i(s_i-s_{i-1})\inf_{[s_{i-1},s_i]}X\right\}`, $`U=\inf_\mathbf{s}\left\{\sum_i(s_i-s_{i-1})\sup_{[s_{i-1},s_i]}X\right\}`.
- Since $`\int_0^1 X(t)\,dt` exists, $`L=U=\int_0^1 X(t)\,dt`.

## Expectations and Riemann Integrals

- View $`L_\mathbf{s},U_\mathbf{s}` as simple RVs: $`\BE(L_\mathbf{s})=\sum_i(s_i-s_{i-1})\inf_{[s_{i-1},s_i]}X`, similarly for $`U_\mathbf{s}`. So $`L=\sup_\mathbf{s}\BE(L_\mathbf{s})`, $`U=\inf_\mathbf{s}\BE(U_\mathbf{s})`.
- For each $`n`, find simple $`L_n\leq X` with $`\BE(L_n)\geq L-1/n`, and simple $`U_n\geq X` with $`\BE(U_n)\leq U+1/n`.
- Let $`A_n=\max(L_1,\ldots,L_n)`, $`B_n=\min(U_1,\ldots,U_n)` — increasing, resp. decreasing, in $`n`.

## Expectations and Riemann Integrals

- Since $`L_n\leq A_n\leq X\leq B_n\leq U_n`: $`L\leq \lim_n\BE(A_n)\leq\lim_n\BE(B_n)\leq U`, so $`\lim_n\BE(A_n)=\lim_n\BE(B_n)=L=U=\int_0^1X(t)\,dt`.
- If $`A_n\to X`, then $`X` is a random variable, and by MCT $`\lim_n\BE(A_n)=\BE(X)=\int_0^1X(t)\,dt`.

## Expectations and Riemann Integrals: $`A_n \to X`$ Almost Surely

- Let $`S_k=\{\omega : \lim_n(B_n-A_n)(\omega)\geq 1/k\}` — the set where the limits of $`A_n,B_n` differ by at least $`1/k`. If $`\BP(S_k)=0` for every $`k`, then (since $`A_n\leq X\leq B_n`) both converge to $`X` with probability $`1`.
- $`0=\lim_n\BE(B_n-A_n)\geq\frac1k\BP(S_k)`, so $`\BP(S_k)=0`.
- Then $`\BP\left(\lim_n A_n<X\right)\leq\BP\left(\lim_nA_n<\lim_nB_n\right)\leq\BP\left(\bigcup_k S_k\right)\leq\sum_k\BP(S_k)=0`. So $`\{A_n\}\nearrow X` almost surely.
- **Conclusion:** every Riemann integrable $`X(t)` on $`[0,1]` is a random variable over Lebesgue measure, with $`\BE(X)=\int_0^1 X(t)\,dt`.
