-- Don't use a module for the slides yet: a missing `import all` leads to docstrings
-- not showing up in hovers.

import VersoSlides

open VersoSlides

#doc (Slides) "STAT 7200 — Chapter 3: Further Probabilistic Foundations" =>

# STAT 7200

Chapter 3: Further Probabilistic Foundations

Taylor R. Brown

# Source

Based on Jeffrey Rosenthal, *A First Look at Rigorous Probability Theory*, Sections 3.1–3.5.

# Random Variable: Definition
%%%
vertical := true
%%%

- On the probability triple $`(\Omega, \mathcal{F}, \BP)`, we define a random variable $`X : \Omega \to \mathbf{R}` if

  $`\{\omega: X(\omega) \leq x \} \in \mathcal{F}` for any $`x\in \mathbf{R}` or

  $`\{\omega: X^{-1}(B) \in \mathcal{F}\}` for any $`B\in \mathcal{B}`.

## Random Variable: Definition

- The second condition certainly implies the first condition. To see why the first condition implies the second condition, define $`\mathcal{A}=\{A \subseteq \mathbf{R} : X^{-1}(A)\in \mathcal{F}\}`. $`\mathcal{A}` is a $`\sigma`-algebra. Moreover, for any $`x \in \mathbf{R}`, $`(-\infty, x] \in \mathcal{A}`. Last, by definition of the Borel $`\sigma`-algebra, $`\mathcal{B} \subseteq \mathcal{A}`. So, for any $`B\in \mathcal{B}`, $`X^{-1}(B) \in \mathcal{F}`.

## Random Variable: Definition

- $`X` is a "measurable" function from $`\Omega` to $`\mathbf{R}`. Generally speaking, we say a function from $`(\Omega_1, \mathcal{F}_1,\BP_1)` to $`(\Omega_2, \mathcal{F}_2,\BP_2)` is measurable if the inverse image of any measurable set in $`\Omega_2` is also measurable in $`\Omega_1`.

# Proposition 3.1.5
%%%
vertical := true
%%%

- The indicator of a measurable set $`A` (written $`1_A(\omega)`) is a random variable. Take any $`B \in \mathcal{B}`. $`1` can be in $`B` and/or $`0` can be in $`B`, or neither. $`X^{-1}(B)` is then either $`A`, $`A^c`, $`\Omega` or $`\emptyset`, all of which are in $`\mathcal{F}`.

## Proposition 3.1.5

- $`X+c` and $`cX` are random variables if $`X` is.

## Proposition 3.1.5

- $`X^2` is an rv if $`X` is. $`\{X^2 \le y\} = \{ - \sqrt{y} \le X \le \sqrt{y} \} \in \mathcal{F}`.

# Proposition 3.1.5 (continued)
%%%
vertical := true
%%%

- If $`X` and $`Y` are r.v.s., then $`X+Y` is still a random variable, as:

  $`\{X+Y< z\}=\bigcup_{r \in \mathbb{Q}} \{X< r\} \cap \{Y< z-r\}`

## Proposition 3.1.5 (continued)

- If $`Z_1, Z_2, \ldots` are r.v.s., and $`\lim_{n\rightarrow \infty} Z_n(\omega)` exists for every $`\omega`, then $`Z=\lim_{n\rightarrow \infty} Z_n` is also a random variable:

$$`\{Z\leq z\} = \bigcap_{m=1}^{\infty} \{Z < z+\tfrac{1}{m}\} = \bigcap_{m=1}^{\infty} \{ \limsup_{n} Z_n(\omega) < z+\tfrac{1}{m}\}`

$$`= \bigcap_{m=1}^{\infty} \bigcup_{N =1}^{\infty} \bigcap_{n=N}^{\infty} \{ Z_n(\omega) < z+\tfrac{1}{m}\}`

## Proposition 3.1.5 (continued)

- That is: $`Z\leq z` iff for every tolerance $`1/m`, eventually (for all $`n` past some $`N`) $`Z_n` is within $`1/m` of being $`\leq z`.

- The naive two-line version without the $`\tfrac1m` layer is not quite right: for a decreasing sequence $`c_n\downarrow L`, "$`L\leq z`" is *not* equivalent to "$`\exists n, c_n\leq z`" in general — e.g. $`c_n = z+\tfrac1n \downarrow z`, where $`L=z\leq z` holds but no finite $`c_n` is $`\leq z`.

- *Formalization note.* Both identities above now match what the Lean proof needs exactly in spirit — `X+Y`'s strict version is formalized directly (`preimage_Iio_add`), while `Z`'s triple-nested $`\varepsilon`-net identity is equivalent to, but more work to formalize than, Mathlib's general pointwise-limit-of-measurable-functions fact, which is what the Lean development cites instead.

# Independence: Definition
%%%
vertical := true
%%%

- A collection of events $`\{A_{\alpha}\}_{\alpha\in I}` (can be finite, countable or uncountable) are independent if and only if for all finite subsets $`(\alpha_1, \ldots, \alpha_J)\subseteq I`, $`P(\bigcap_{j=1}^J A_{\alpha_j})=\prod_{j=1}^J P(A_{\alpha_j})`.

- *Remark.* It is possible to have any two of three events be independent but the three together not. E.g. throw a fair die twice; let $`A=\{\text{First toss is even}\}`, $`B=\{\text{Second toss is odd}\}`, $`C=\{\text{Sum of the first and second dice is even}\}`.

## Independence: Definition

- A collection of random variables $`\{X_{\alpha}\}_{\alpha\in I}` are independent if and only if for all finite subsets $`(\alpha_1, \ldots, \alpha_J)\subseteq I`, and all Borel sets $`S_1, \ldots, S_J`, $`P(X_{\alpha_1}\in S_1, \ldots, X_{\alpha_J}\in S_J)= P(X_{\alpha_1}\in S_1)\ldots P( X_{\alpha_J}\in S_J)`.

## Independence: Definition

- If random variables $`X` and $`Y` are independent, then $`f(X)` and $`g(Y)` are also independent for measurable functions $`f` and $`g`.

- *Formalization note.* Our Lean `IndepEvents` definition is stated directly in the (standard, equivalent) complement-closed form, since Borel–Cantelli II needs it; the slide's plain product formula is recovered as the special case with no complements taken.

# Independence and Uniqueness of Measure
%%%
vertical := true
%%%

:::frame
*Proposition.* Let $`X` and $`Y` be random variables jointly defined on the probability triple $`(\Omega, \mathcal{F}, \BP)`. Then $`X` and $`Y` are independent if and only if $`\BP(X\leq x, Y\leq y)=\BP(X\leq x)\BP (Y\leq y)` for all real numbers $`x` and $`y`.
:::

## Independence and Uniqueness of Measure

- *Proof.* The "only if" part is trivial. To prove the "if" part, we need to show $`\BP(X\leq x, Y\leq y)=\BP(X\leq x)\BP (Y\leq y)` implies $`\BP(X\in A, Y\in B)=\BP(X\in A)\BP (Y\in B)` for all Borel sets $`A` and $`B`, which requires the uniqueness of extension theorem.

- Define $`\mathbf{Q}_x(S)=\BP(X\leq x, Y\in S)/\BP(X\leq x)` for fixed $`x` with $`\BP(X\leq x)>0`. We can verify $`\mathbf{Q}_x` is a proper probability measure over $`\mathcal{B}`. Furthermore, since $`\BP(X\leq x, Y\leq y)=\BP(X\leq x)\BP (Y\leq y)`, we have $`\mathbf{Q}_x((-\infty, y])=\mathbf{P}(Y\leq y)`. Then the uniqueness of the extension theorem ensures that $`\mathbf{Q}_x(B)=\BP(Y\in B)` for all Borel sets $`B`, which further implies $`\BP(X\leq x, Y\in B)=\BP(X\leq x)\BP( Y\in B)`.

## Independence and Uniqueness of Measure: continued

- As $`\BP(X\leq x, Y\in B)=\BP(X\leq x)\BP( Y\in B)` for any $`x` and Borel set $`B`. Let us define another function $`\mathbf{R}_B (X\in S)=\BP(X\in S, Y\in B)/\BP(Y\in B)` for fixed $`B`. Again, $`\mathbf{R}_B` is a proper probability measure.

- We can also verify that $`\mathbf{R}_B (X\leq x)=\BP(X\leq x)`. Then by the uniqueness of extension theorem again, $`\mathbf{R}_B(X \in (-\infty,x]) = P(X \le x)` guarantees $`\BP(X\in S, Y\in B)=\mathbf{R}_B (X\in S)\BP(Y\in B)=\BP(X\in S)\BP(Y\in B)`.

- If either $`A` or $`B` is empty, the equation holds trivially.

- *Formalization note.* Mirrors the above two-measure argument exactly, via `MeasureTheory.Measure.ext_of_Iic` — Mathlib's ℝ-specialized, already-packaged instance of Chapter 2's own Uniqueness of Extension Theorem. We avoid dividing by $`\BP(X\le x)`, instead comparing the two *unnormalized* finite measures $`(P.restrict(X^{-1}(-\infty,x])).map\ Y` and $`\BP(X\le x) \bullet P.map\ Y`, so no case split on $`\BP(X\le x)=0` is needed.

# Continuity of Probability (Proposition 3.3.1)
%%%
vertical := true
%%%

- *Limit of Increasing and Decreasing Events*: the limit of an increasing sequence of events $`A_1, A_2,\cdots` where $`A_1\subseteq A_2\subseteq \cdots` is defined as the union: $`\lim_{n\rightarrow \infty} A_n=\bigcup_n A_n`. For a decreasing sequence $`A_1, A_2,\ldots` where $`A_1\supseteq A_2\supseteq \cdots`, the limit is defined as the intersection: $`\lim_{n\rightarrow \infty} A_n=\bigcap_n A_n`.

- *Continuity of Probabilities*: in the above scenarios, by countable additivity, $`\lim_{n\rightarrow \infty}\BP(A_n)=\BP(A)`.

## Continuity of Probability (Proposition 3.3.1)

- If $`\{A_n\} \nearrow A`, define $`B_k = A_k \cap A_{k-1}^c`:

$$`\BP(\lim_n A_n) = \BP(\cup_{k\ge1} A_k) = \BP(\cup_{k\ge1} B_k) = \sum_{k = 1}^\infty \BP(B_k)`

$$`= \lim_{n \to \infty} \sum_{k = 1}^n \BP(B_k) = \lim_{n \to \infty} \BP( \cup_{ k =1}^n B_k) =\lim_{n \to \infty} \BP(A_n)`

## Continuity of Probability (continued)

- If $`\{A_n\} \searrow A := \lim_{n} A_n`, then $`\{A_n^c\} \nearrow A^c`, and:

$$`\BP(\lim_n A_n) = \BP(\cap_n A_n) = 1- \BP(\cup_n A_n^c) = 1 - \lim_{n \to \infty}\BP(A_n^c) = \lim_n \BP( A_n)`

- Not every sequence of events has a limit. E.g. on $`([0,1],\mathcal{M},\BP)` consider $`A_n = [0,\frac{3}{4})` if $`n` is even, and $`[\frac{1}{3},1]` if $`n` is odd.

- Recall, for real-valued sequences: $`\liminf_{n\rightarrow \infty} x_n=\lim_{n\rightarrow \infty} (\inf_{m\geq n} x_m)`, $`\limsup_{n\rightarrow \infty} x_n=\lim_{n\rightarrow \infty} (\sup_{m\geq n} x_m)`. We'll apply the same idea to events.

- *Formalization note.* We cite Mathlib's already-packaged `tendsto_measure_iUnion_atTop`/`tendsto_measure_iInter_atTop` for this proposition, rather than re-deriving the disjointification argument a third time (Chapter 2's own `M_iUnion`/`PStar_iUnion_of_disjoint` proofs already carried it out in full, twice).

# Limits of Events
%%%
vertical := true
%%%

- *Limit Infimum and Limit Supremum of Events*: for *any* sequence of events $`A_1, A_2,\ldots` define:

$$`\limsup_{n\rightarrow \infty} A_n=\bigcap_{n=1}^{\infty} \bigcup_{k=n}^{\infty} A_k; \qquad \liminf_{n\rightarrow \infty} A_n=\bigcup_{n=1}^{\infty} \bigcap_{k=n}^{\infty} A_k`

- $`C_n := \bigcup_{k=n}^{\infty} A_k` is decreasing, so its limit is an intersection.
- $`D_n := \bigcap_{k=n}^{\infty} A_k` is increasing, so its limit is a union.

## Limits of Events (continued)

- $`\left[ \limsup_{n\rightarrow \infty} A_n \right]^c = \liminf_{n\rightarrow \infty} A_n^c`
- $`\liminf_n A_n \subseteq \limsup_n A_n`.

- The event $`\limsup_{n\rightarrow \infty} A_n` occurs if for any $`n\in \mathbf{N}`, there is at least one $`k \geq n` such that $`A_k` occurs ("$`A_n` infinitely often", "$`A_n` i.o.").

- The event $`\liminf_{n\rightarrow \infty} A_n` occurs if there is an $`n\in \mathbf{N}` such that all the events $`A_k` with $`k\geq n` occur ("$`A_n` almost always", "$`A_n` a.a.").

## Limits of Events: Examples

- Consider $`([0,1],\mathcal{B},\BP)` and $`A_n = [0,\frac{3}{4})` if $`n` is even, $`[\frac{1}{3},1]` if $`n` is odd. What is $`\{A_n \text{ i.o.}\}`? What is $`\{A_n \text{ a.a}\}`?

- Consider $`([0,1],\mathcal{B},\BP)` and $`A_n = [0,1/2)` if $`n` is even, $`[1/2,1]` if $`n` is odd. What is $`\{A_n \text{ i.o.}\}`? What is $`\{A_n \text{ a.a}\}`?

- Consider the infinite fair coin tossing experiment and let $`H_n` be the event that the $`n`th toss is heads. What is $`\{H_n \text{ i.o.}\}`? What is $`\{H_n \text{ a.a.}\}`?

- *Formalization note.* `Filter.limsup`/`Filter.liminf` of a sequence of sets along `atTop` (the complete lattice `Set Ω`) already specialize, via Mathlib's generic `limsup_eq_iInf_iSup_of_nat`, to exactly the $`\bigcap_n\bigcup_{k\ge n}`/$`\bigcup_n\bigcap_{k\ge n}` formulas above — no bespoke definition needed.

# Proposition 3.4.1
%%%
vertical := true
%%%

:::frame
*Proposition.*
$$`\BP(\liminf_{n\rightarrow \infty} A_n) \leq \liminf_{n\rightarrow \infty} \BP(A_n)\leq \limsup_{n\rightarrow \infty} \BP(A_n)\leq \BP(\limsup_{n\rightarrow \infty} A_n)`
:::

## Proposition 3.4.1: proof

- *Proof.* By the continuity of probability,

  $`\BP(\limsup_{n\rightarrow \infty} A_n)=\BP(\bigcap_{n=1}^{\infty} \bigcup_{k=n}^{\infty} A_k)=\lim_{n\rightarrow \infty} \BP(\bigcup_{k=n}^{\infty} A_k) = \limsup_{n\rightarrow \infty} \BP(\bigcup_{k=n}^{\infty} A_k) \geq \limsup_{n\rightarrow \infty} \BP(A_n )`

- Similarly, $`\BP(\liminf_{n\rightarrow \infty} A_n) \leq \liminf_{n\rightarrow \infty} \BP(A_n)`. And $`\liminf_{n\rightarrow \infty} \BP(A_n)\leq \limsup_{n\rightarrow \infty} \BP(A_n)` by the definitions of limit infimum/supremum of real numbers.

# Borel-Cantelli Lemma
%%%
vertical := true
%%%

:::frame
*Theorem.* For $`A_1,A_2,\ldots \in \mathcal{F}`:

(i) If $`\sum_n \BP(A_n)<\infty`, then $`\BP(\limsup_n A_n)=0`.

(ii) If $`\sum_n \BP(A_n)=\infty` and $`\{A_n\}` are independent, then $`\BP(\limsup_n A_n)=1`.
:::

## Borel-Cantelli Lemma: proof of (i)

- *Proof of (i):* $`\BP(\limsup_n A_n)= \BP(\bigcap_{m=1}^{\infty}\bigcup_{k=m}^{\infty} A_k) \leq \BP(\bigcup_{k=m}^{\infty} A_k) \leq \sum_{k=m}^{\infty} \BP(A_k)`, which converges to $`0` as $`m\rightarrow \infty` if $`\sum_n \BP(A_n)<\infty`.

## Borel-Cantelli Lemma: proof of (ii)

- *Proof of (ii):* We need to show $`\BP((\limsup_n A_n)^c)=\BP(\bigcup_{n=1}^{\infty} \bigcap_{k=n}^{\infty} A_k^c)=0`. It suffices to show $`\BP( \bigcap_{k=n}^{\infty} A_k^c)=0` for any $`n\in \mathbf{N}`.

- By independence, $`\BP( \bigcap_{k=n}^{\infty} A_k^c)\leq \BP( \bigcap_{k=n}^{m} A_k^c)=\prod_{k=n}^m (1-\BP(A_k))`.

- Since for any real number $`1-x\leq e^{-x}`, and $`\sum_{k=n}^{\infty} \BP(A_k)=\infty`:

  $`\prod_{k=n}^m (1-\BP(A_k))\leq \prod_{k=n}^m e^{-\BP(A_k)}=e^{-\sum_{k=n}^m \BP(A_k)}\rightarrow 0` as $`m\rightarrow \infty`.

- Thus $`\BP( \bigcap_{k=n}^{\infty} A_k^c)=0` for any $`n\in \mathbf{N}`, and $`\BP(\limsup_n A_n)=1`.

- *Formalization note.* (ii) is proved from scratch following exactly this elementary argument (`Real.add_one_le_exp` termwise), *not* by citing Mathlib's `ProbabilityTheory.measure_limsup_eq_one`, which uses an unrelated martingale/conditional-expectation technique.

# Borel-Cantelli Lemma: Example
%%%
vertical := true
%%%

- Going back to the infinite coin tossing example, let $`H_n` be the event that the $`n`th toss comes up "Heads," with $`\BP(H_n)=p>0`. As these events are independent and $`\sum_n \BP(H_n)=\infty`, $`\BP(\limsup_n H_n)=1`. That is, if you toss a coin infinitely many times with a nonzero chance of heads, then with probability $`1` you see infinitely many heads.

## Borel-Cantelli Lemma: Example

- Another example: define $`B_n : H_n \cap \cdots \cap H_{n+999}`. Although $`\sum_n \BP(B_n)=\infty`, the Borel-Cantelli lemma is not *directly* applicable, as $`\{B_n\}` are not independent.

## Borel-Cantelli Lemma: Example

- However, we can focus on a subsequence: $`\{B_{k_n}\}`, where $`k_n=1+(n-1)\cdot 1000`. $`\{B_{k_n}\}` is a sequence of independent events, and we can use the Borel-Cantelli lemma to show that $`B_{k_n}` occurs infinitely often, so $`B_n` must occur infinitely often as well.

- This lemma will be very useful when we discuss the relationship between convergence almost surely and convergence in probability.
