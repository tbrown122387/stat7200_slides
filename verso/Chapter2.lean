-- Don't use a module for the slides yet: a missing `import all` leads to docstrings
-- not showing up in hovers.

import VersoSlides

open VersoSlides

#doc (Slides) "STAT 7200 — Chapter 2: Probability Triples" =>

# STAT 7200

Chapter 2: Probability Triples

Taylor R. Brown

# Source

Based on Jeffrey Rosenthal, *A First Look at Rigorous Probability Theory*, Sections 2.1–2.6.

# Probability Triple
%%%
vertical := true
%%%

- *Probability Triple.* All probability models are built on a triple $`(\Omega,\mathcal{F}, P)`, the sample space, $`\sigma`-algebra and probability measure.
- $`\Omega` is the sample space, the set of all possible outcomes.

## Probability Triple

- $`\mathcal{F}` is a collection of measurable subsets of $`\Omega`, a $`\sigma`-algebra. For a collection $`\mathcal{F}` to be qualified as a $`\sigma`-algebra, the following conditions must be met:

  a) $`\emptyset \in \mathcal{F}`; b) If $`A \in \mathcal{F}` then $`A^c\in \mathcal{F}`.

  c) If $`A_1, A_2,\ldots\in \mathcal{F}` implies $`\bigcup_{n=1}^{\infty} A_n \in \mathcal{F}`.

  We can prove that a $`\sigma`-algebra must also closed under countable intersection, finite union and finite intersection.

## Probability Triple

- $`P: \mathcal{F} \to [0,1]` is the probability measure. It must satisfy the following axioms: a) $`P(A)\geq 0` for any $`A\in \mathcal{F}`. b) $`P(\Omega)=1`; c) Countable additivity.

  More properties regarding probability measure can be found in section 2.1.

# Probability Triples with Finite or Countable Sample Spaces
%%%
vertical := true
%%%

- Suppose the sample space is countable or finite: $`\Omega=\{\omega_1, \omega_2,\ldots\}`. Then we may define probability measure in the following way:

## Probability Triples with Finite or Countable Sample Spaces

- $`\mathcal{F}` is chosen as the power set, the collection of all possible subsets of $`\Omega`.

## Probability Triples with Finite or Countable Sample Spaces

- Suppose $`\{a_1, a_2, \ldots\}` is any sequence with the same cardinality as $`\Omega`. Suppose further that $`0\leq a_i \leq 1, \sum_i a_i=1`. Then we can define the probability measure as:

$$`P(\omega_i)=a_i \text{ for all } \omega_i \in \Omega`

$$`P(A)=\sum_{i: \omega_i \in A} a_i`

## Probability Triples with Finite or Countable Sample Spaces

- It is easy to check that the above definition leads to a proper probability triple: $`\mathcal{F}` is a $`\sigma`-algebra and the probability measure $`P` defined satisfies all the axioms of probability.

# Probability Triple with Uncountable Sample Space
%%%
vertical := true
%%%

- We have already discussed that it is impossible to define probability measure on *all* the possible subsets. Still, we expect that the $`\sigma`-algebra should contain certain subsets, such as intervals.

## Probability Triple with Uncountable Sample Space

- *Borel $`\sigma`-algebra* can be defined as the smallest $`\sigma`-algebra that contains all the open intervals $`(a,b)`.

## Probability Triple with Uncountable Sample Space

- According to the fact that $`\sigma`-algebra is closed under complements, unions and intersections (both finite and countable), we can show that the Borel $`\sigma`-algebra must also contain other intervals as well: ($`\emptyset, \{a\}, [a,b], (a,b], [a,b), [a,\infty), (a,\infty), (-\infty,a), (-\infty,a]`)

## Probability Triple with Uncountable Sample Space

- For instance, $`[a,b]` must be a Borel Set since $`[a,b]=(a,b) \cup \cap_{n=1}^\infty (a-\frac{1}{n}, a+\frac{1}{n} ) \cup \cap_{n=1}^\infty (b-\frac{1}{n}, b+\frac{1}{n} )`.

# Getting ready for next class
%%%
vertical := true
%%%

- $`\mathcal{J} := \{\text{ empty, singleton, closed, open, right/ left closed (all) intervals in } [0,1] \}`
- $`\mathcal{B}_0 := \{ \text{all finite unions of elements from } \mathcal{J} \}`
- $`\mathcal{B}_1 := \{ \text{all finite or countable unions of elements from } \mathcal{J} \}`

## Getting ready for next class

Try showing

- Exercise 2.2.3.: Prove $`\mathcal{J}` is a semialgebra.
- Exercise 2.2.5: Prove $`\mathcal{B}_0` is an algebra, but not a $`\sigma`-algebra.
- Exercise 2.4.7: Prove $`\mathcal{B}_1` is still not a $`\sigma`-algebra.

# Constructing Probability Triples
%%%
vertical := true
%%%

- Here we outline the major steps in constructing (complicated) probability triples on a sample space such as $`\Omega=[0,1] \text{ or } \mathbf{R}`.
- 1) Define a "probability measure" $`\mathbf{P}` on $`\mathcal{J}`, which is a collection of subsets of $`\Omega` that forms a _semialgebra_. For instance, $`\mathcal{J}` can be chosen as the collection of all intervals.

## Constructing Probability Triples

- 2) Construct a new function $`\mathbf{P}^*` as an extension of $`P` over *all* subsets of $`\Omega`. $`\mathbf{P}^*` is usually not a proper probability measure for all the subsets of $`\Omega`.

## Constructing Probability Triples

- 3) Based on $`\mathbf{P}^*`, we construct a new collection of subsets, denoted as $`\mathcal{M}`. $`\mathcal{M}` stands for "measurable."
- 4) $`\mathcal{M}` is a $`\sigma`-algebra and $`\mathbf{P}^*` is a proper probability measure on $`\mathcal{M}`.

## Constructing Probability Triples

- 5) $`\mathcal{J} \subseteq \mathcal{M}` and the extension from $`\mathbf{P}` to $`\mathbf{P}^*` is "unique."
- The above steps lead to a probability triple $`\{\Omega, \mathcal{M}, \mathbf{P}^*\}`.

# Semialgebra
%%%
vertical := true
%%%

- *Semialgebra.* Let $`\mathcal{J}` be a collection of subsets of $`\Omega`. $`\mathcal{J}` is a semialgebra if

  a) $`\emptyset, \Omega \in \mathcal{J}`.

  b) If $`A_1, A_2, \ldots, A_k \in \mathcal{J}`, then $`\bigcap_{i=1}^k A_i \in \mathcal{J}`. (Closed under finite intersections)

  c) If $`A \in \mathcal{J}`, then there is a pairwise disjoint sequence of sets $`B_1, B_2,\ldots, B_m \in \mathcal{J}` such that $`A^c=\bigcup_{i=1}^m B_i`.

## Semialgebra

:::frame
*Proposition (Exercise 2.2.3).* $`\mathcal{J}=\{\text{ All "intervals" contained in [0,1] (or } \mathbf{R})\}` is a semialgebra.
:::

- *Remark.* The notion of an "interval" includes singletons and open/closed/half-open/empty intervals.

# Algebra
%%%
vertical := true
%%%

- *Algebra.* Let $`\mathcal{B}_0` be a collection of subsets of $`\Omega`. $`\mathcal{B}_0` is an *algebra* if

  a) $`\emptyset \in \mathcal{B}_0`.

  b) If $`A\in \mathcal{B}_0`, then $`A^c \in \mathcal{B}_0`. (Closed under complement)

  c) If $`A_1, \ldots, A_m \in \mathcal{B}_0`, then $`\bigcup_{i=1}^m A_i \in \mathcal{B}_0`.

## Algebra

- *Remark.* It's nearly the same as the definition for a $`\sigma`-algebra, except the union in c) is *finite*.
- *Remark.* b), c) and De Morgan's law together imply further that algebras are closed under finite intersections, as well.

## Algebra

:::frame
*Proposition (Exercise 2.2.5).* $`\mathcal{B}_0=\{\text{ All finite unions of "intervals" in [0,1] (or } \mathbf{R})\}` is an algebra.
:::

# Extension Theorem
%%%
vertical := true
%%%

:::frame
*Theorem (The Extension Theorem).* Let $`\mathcal{J}` be a semialgebra of subsets of $`\Omega` and $`\mathbf{P} : \mathcal{J} \to [0,1]` such that:

a) $`\mathbf{P} (\emptyset)=0, \mathbf{P}(\Omega)=1`.
:::

## Extension Theorem

:::frame
*Theorem, continued.*

b) $`\BP(\bigcup_{i=1}^k A_i)\geq \sum_{i=1}^k \BP(A_i)` whenever $`A_1,\ldots,A_k \in\mathcal{J}`, $`\bigcup_{i=1}^k A_i \in\mathcal{J}`, and $`A_1,\ldots,A_k` are pairwise disjoint (_finite superadditivity_).
:::

## Extension Theorem

:::frame
*Theorem, continued.*

c) $`\BP(A)\leq \sum_{n} \BP(A_n)` whenever $`A,A_1,A_2,\ldots \in\mathcal{J}`, and $`A\subseteq \bigcup_{n} A_n` (_countable monotonicity_).

Then there is a $`\sigma`-algebra $`\mathcal{M} \supseteq \mathcal{J}` and a countably-additive probability measure $`\BP^*` on $`\mathcal{M}` such that $`\BP^*(A)=\BP(A)` for all $`A\in \mathcal{J}`.
:::

# Outer Measure $`\BP^*`
%%%
vertical := true
%%%

- *Remarks:* $`\BP^*` is a function defined over *all* subsets of $`\Omega` (but its definition makes use of only sets from $`\mathcal{J}`) but it isn't necessarily a probability measure if you're looking at all of these subsets.

## Outer Measure $`\BP^*`

- For any $`A\subseteq \Omega`

$$`\BP^*(A):=\inf_{A_1,A_2,\ldots \in \mathcal{J}, A\subseteq \bigcup_i A_i} \sum_i \BP(A_i)`

## Outer Measure $`\BP^*`

:::frame
*Lemma.* Outer measure satisfies the following properties:

a) $`\BP^*(\emptyset)=0.`

b) $`\BP^*(A)\leq \BP^*(B)\text{ if } A\subseteq B.` (Monotonicity)

c) $`\BP^*(A)= \BP(A)\text{ if } A\in \mathcal{J}.` ($`\BP^*` is an extension of $`\BP`)
:::

# Outer Measure $`\BP^*` is Countably Subadditive
%%%
vertical := true
%%%

:::frame
*Lemma (2.3.6).* Outer measure $`\BP^*` is countably subadditive:

$`\BP^*(\bigcup_{n=1}^{\infty} B_n)\leq \sum_{n=1}^{\infty} \BP^* (B_n) \text{ for any }B_1, B_2,\ldots \subseteq \Omega`
:::

## Outer Measure $`\BP^*` is Countably Subadditive

- *Proof:* The key is $`\BP^* (A)` is defined as the infimum of the countable unions of sets in $`\mathcal{J}` that "cover" $`A`.
- 1) Given $`\varepsilon>0`, for each $`B_n`, there must be a sequence $`\{C_{nk}\}_{k=1}^{\infty}`, s.t. $`C_{nk}\in \mathcal{J}`, $`B_n \subseteq \bigcup_k C_{nk}` and $`\sum_k \BP(C_{nk}) < \BP^* (B_n)+\varepsilon/2^n` (small typo in book)

## Outer Measure $`\BP^*` is Countably Subadditive

- 2) Since $`\bigcup_{n=1}^{\infty} B_n \subseteq \bigcup_{n, k} C_{n,k}`, $`\BP^*(\bigcup_{n=1}^{\infty} B_n) \leq \sum_{n, k} \BP(C_{n,k}) < \sum_n \BP^* (B_n)+\varepsilon`.
- 3) As $`\varepsilon` is an arbitrary positive constant, we must have $`\BP^*(\bigcup_{n=1}^{\infty} B_n)\leq \sum_{n=1}^{\infty} \BP^* (B_n)`.

# $`\mathcal{M}`: The Measurable Sets
%%%
vertical := true
%%%

- Outer measure cannot always be a probability measure over *all* subsets of $`\Omega` (recall Proposition 1.2.6). Define a refined collection of subsets using $`\BP^*`:

$$`\mathcal{M}=\{A\subseteq \Omega : \BP^*(A\cap E)+\BP^*(A^c\cap E)=\BP^*(E) \text{ for all }E\subseteq \Omega \}`

## $`\mathcal{M}`: The Measurable Sets

:::frame
*Lemma.* We have the following results regarding $`\mathcal{M}`:

a) $`\emptyset \in \mathcal{M}, \Omega \in \mathcal{M}`

b) $`\text{If } A \in \mathcal{M}, \text{then } A^c \in \mathcal{M}` (Closed under complement)
:::

## $`\mathcal{M}`: The Measurable Sets

- *Remark:* We often need to verify that a given set $`A\in \mathcal{M}`. By the countable subadditivity of our outer measure, we always have $`\BP^*(E) \leq \BP^*(A\cap E)+\BP^*(A^c\cap E)` for all $`E\subseteq \Omega`. If it's easier, we only need to verify $`\BP^*(E) \geq \BP^*(A\cap E)+\BP^*(A^c\cap E)` for all $`E\subseteq \Omega`. This can be achieved by using the finite superadditivity of $`\BP`.

# $`\mathcal{M}` and $`\BP^*`
%%%
vertical := true
%%%

- We still need to show that $`\mathcal{M}` is a $`\sigma`-algebra and $`\BP^*` is a proper probability measure over $`\mathcal{M}`. A review of our results so far:

## $`\mathcal{M}` and $`\BP^*`

- $`\mathcal{M}=\{A: A\subseteq \Omega, \BP^*(A\cap E)+\BP^*(A^c\cap E)=\BP^*(E) \text{ for all }E\subseteq \Omega \}`.

  We already have $`\emptyset \in \mathcal{M}, \Omega \in \mathcal{M}` and $`\mathcal{M}` is closed under complement. So we still need to prove that $`\mathcal{M}` is closed under countable unions.

## $`\mathcal{M}` and $`\BP^*`

- Regarding $`\BP^*`, for any $`A\in\mathcal{M}`, first, $`\BP^*(A)\geq 0`; second, in the definition of $`\mathcal{M}`, by choosing $`E=\Omega`, we have $`\BP^*(A)=1- \BP^*(A^c)`. So we still need to show that, on $`\mathcal{M}`, $`\BP^*` is countably additive.

## $`\mathcal{M}` and $`\BP^*`

- Countable additivity of $`\BP^*` is shown in the next lecture, as well as the fact that $`\mathcal{M}` is a $`\sigma`-field.

# Extension Theorem
%%%
vertical := true
%%%

:::frame
*Theorem (The Extension Theorem).* Let $`\mathcal{J}` be a semialgebra of subsets of $`\Omega`, $`\mathbf{P}` a function from $`\mathcal{J}` to $`[0,1]` with the following properties:

a) $`\mathbf{P} (\emptyset)=0, \mathbf{P}(\Omega)=1`.
:::

## Extension Theorem

:::frame
*Theorem, continued.*

b) $`\BP(\bigcup_{i=1}^k A_i)\geq \sum_{i=1}^k \BP(A_i)` whenever $`A_1,\ldots,A_k \in\mathcal{J}`, $`\bigcup_{i=1}^k A_i \in\mathcal{J}`, and $`A_1,\ldots,A_k` are pairwise disjoint (_finite superadditivity_).
:::

## Extension Theorem

:::frame
*Theorem, continued.*

c) $`\BP(A)\leq \sum_{n} \BP(A_n)` whenever $`A,A_1,A_2,\ldots \in\mathcal{J}`, and $`A\subseteq \bigcup_{n} A_n` (_countable monotonicity_).

Then there is a $`\sigma`-algebra $`\mathcal{M} \supseteq \mathcal{J}` and a probability measure $`\BP^*` on $`\mathcal{M}` such that $`\BP^*(A)=\BP(A)` for all $`A\in \mathcal{J}`.
:::

# Constructing Probability Triples I
%%%
vertical := true
%%%

- Goal: constructing complicated probability triples on sample space $`\Omega`
- 1) Select $`\mathcal{J}`, a collection of subsets of $`\Omega` that forms a _semialgebra_. A semialgebra includes empty set and sample space, closed under finite intersections, and the complement of a set in $`\mathcal{J}` can be represented as the unions of disjoint sets from $`\mathcal{J}`.

## Constructing Probability Triples I

- 2) Define a function $`\mathbf{P}` from $`\mathcal{J}` to $`[0,1]` that is finitely superadditive, countably monotonic and $`P(\emptyset)=0, P(\Omega)=1`.

## Constructing Probability Triples I

- 3) Construct outer measure $`\BP^*` over all subsets of $`\Omega` based on $`P`:

$$`\BP^*(A)=\inf_{A_1,A_2\ldots \in \mathcal{J}, A\subseteq \bigcup_i A_i} \sum_i \BP(A_i)`

  We have shown that the outer measure is an extension of $`\mathbf{P}`, is monotonic and countably subadditive over *all* subsets.

# Constructing Probability Triples II
%%%
vertical := true
%%%

- 4) We constructed a new collection of subsets, $`\mathcal{M}`:

$$`\mathcal{M}:=\{A: A\subseteq \Omega, \BP^*(A\cap E)+\BP^*(A^c\cap E)=\BP^*(E) \text{ for all }E\subseteq \Omega \}`

  We have shown that $`\mathcal{M}` includes the empty set and sample space, and is closed under complement. And based on this definition, it is easy to see that $`\BP^*(A)=1-\BP^*(A^c)` for all $`A\in\mathcal{M}`.

## Constructing Probability Triples II

- 5) To verify that $`\mathcal{M}` is a $`\sigma`-algebra and $`\BP^*` is a proper probability measure on $`\mathcal{M}`, we still need to show that $`\mathcal{M}` is closed under countable unions and $`\BP^*` is countably additive on $`\mathcal{M}`.

## Constructing Probability Triples II

- 6) Note that, if we need to verify whether a given set $`A\in \mathcal{M}`: by the countable subadditivity of outer measure, we always have $`\BP^*(E) \leq \BP^*(A\cap E)+\BP^*(A^c\cap E)` for all $`E\subseteq \Omega`. Thus we only need to verify $`\BP^*(E) \geq \BP^*(A\cap E)+\BP^*(A^c\cap E)` for all $`E\subseteq \Omega`.

# $`\BP^*` is Countably Additive over $`\mathcal{M}`
%%%
vertical := true
%%%

:::frame
*Lemma (2.3.9).* For disjoint $`A_1, A_2,\ldots \in \mathcal{M}`, $`\BP^*(\bigcup_n A_n)=\sum_n \BP^*(A_n)`.
:::

## $`\BP^*` is Countably Additive over $`\mathcal{M}`

- *Proof:* We will show the finite additivity first.
- 1) For disjoint $`A_1, A_2 \in \mathcal{M}`, since $`A_1 \in \mathcal{M}`, we have (in the definition of $`\mathcal{M}`, let $`E=A_1\cup A_2`, and $`A=A_1`):

  $`\BP^*(A_1\cup A_2)=\BP^*(A_1\cap (A_1\cup A_2))+\BP^*(A_1^c \cap (A_1\cup A_2))=\BP^*(A_1)+\BP^*(A_2)`

  The finite additivity would then follow as the result of induction.

## $`\BP^*` is Countably Additive over $`\mathcal{M}`

- 2) For a countably disjoint sequence, by the finite additivity and monotonicity of $`\BP^*`, we have

  $`\sum_{i=1}^n \BP^*(A_i)=\BP^*(\bigcup_{i=1}^n A_i)\leq \BP^*(\bigcup_n A_n)`

  Furthermore, $`\sum_n \BP^*(A_n)=\lim_{n\rightarrow \infty} \sum_{i=1}^n \BP^*(A_i) \leq \BP^*(\bigcup_n A_n)`

## $`\BP^*` is Countably Additive over $`\mathcal{M}`

- 3) By the countable subadditivity of $`\BP^*`, we have $`\sum_n \BP^*(A_n) \geq \BP^*(\bigcup_n A_n)`, thus $`\sum_n \BP^*(A_n) = \BP^*(\bigcup_n A_n)` for disjoint sequence of $`\mathcal{M}`.

# $`\mathcal{M}` is Closed under Finite Intersections/Unions
%%%
vertical := true
%%%

:::frame
*Lemma (2.3.10).* If $`A_1, A_2,\ldots, A_n \in \mathcal{M}`, then $`\bigcap_{i=1}^n A_i \in \mathcal{M}` and $`\bigcup_{i=1}^n A_i \in \mathcal{M}`.
:::

## $`\mathcal{M}` is Closed under Finite Intersections/Unions

- *Proof:* Since $`\mathcal{M}` is closed under complement, then by De Morgan's law, $`\mathcal{M}` is closed under finite unions if $`\mathcal{M}` is closed under finite intersections. So we need to show if $`A, B\in \mathcal{M}`, then $`A\cap B\in \mathcal{M}`.

## $`\mathcal{M}` is Closed under Finite Intersections/Unions

- 1) For any $`E\subseteq \Omega`,

$$`\begin{aligned}
& \BP^*(A\cap B \cap E)+\BP^*( (A\cap B)^c \cap E) \\
= {}& \BP^*(A\cap B \cap E)+\BP^*( (A^c\cap B \cap E) \cup (A\cap B^c \cap E) \cup (A^c\cap B^c \cap E) ) \\
\leq {}& \BP^*(A\cap B \cap E)+\BP^*( A^c\cap B \cap E) \\
& + \BP^*(A\cap B^c \cap E) +\BP^*( A^c\cap B^c \cap E) \\
= {}& \BP^*(B \cap E)+\BP^*( B^c \cap E)=\BP^*(E)
\end{aligned}`

## $`\mathcal{M}` is Closed under Finite Intersections/Unions

- 2) By subadditivity, $`\BP^*(E) \leq \BP^*(A\cap B \cap E)+\BP^*( (A\cap B)^c \cap E)`. Thus $`\BP^*(E)=\BP^*(A\cap B \cap E)+\BP^*( (A\cap B)^c \cap E)` and we have $`A\cap B\in \mathcal{M}`.

# $`\mathcal{M}` is Closed under *Countable* Unions of *Disjoint* Sets: I
%%%
vertical := true
%%%

- To show that $`\mathcal{M}` is closed under countable unions of disjoint sets, we need the following result:

:::frame
*Lemma (2.3.11).* Let $`A_1, A_2,\ldots \in \mathcal{M}` be disjoint. Define $`B_n=\bigcup_{i=1}^n A_i`, then for any $`E\subseteq \Omega`, we have $`\BP^*(E\cap B_n)=\sum_{i=1}^n \BP^* (E\cap A_i)`.
:::

## $`\mathcal{M}` is Closed under *Countable* Unions of *Disjoint* Sets: I

- *Proof:* Since $`B_n\in \mathcal{M}` for all $`n\in \mathbf{N}`, and note that $`B_{n-1}\cap B_n=B_{n-1}` and $`B_{n-1}^c\cap B_n=A_{n}`, we have:

$$`\begin{aligned}
\BP^*( E\cap B_n) & = \BP^*( B_{n-1}\cap E\cap B_n)+ \BP^*( B_{n-1}^c \cap E\cap B_n) \\
& = \BP^*( E\cap B_{n-1})+ \BP^*( E\cap A_n)
\end{aligned}`

## $`\mathcal{M}` is Closed under *Countable* Unions of *Disjoint* Sets: I

- It is obvious that $`\BP^*( E\cap B_1)=\BP^*( E\cap A_1)`, then the above equation would allow us to use induction to obtain $`\BP^*(E\cap B_n)=\sum_{i=1}^n \BP^* (E\cap A_i)`.

# $`\mathcal{M}` is Closed under *Countable* Unions of *Disjoint* Sets: II
%%%
vertical := true
%%%

:::frame
*Lemma (2.3.13).* For disjoint $`A_1, A_2,\ldots \in \mathcal{M}`, $`\bigcup_{n} A_n\in \mathcal{M}`.
:::

## $`\mathcal{M}` is Closed under *Countable* Unions of *Disjoint* Sets: II

- *Proof:* Let $`B_n=\bigcup_{i=1}^n A_i`, then for any $`E\subseteq \Omega`

$$`\BP^*( E) = \BP^*( E\cap B_n)+ \BP^*(E\cap B_n^c) = \sum_{i=1}^n \BP^*( E\cap A_{i})+ \BP^*(E\cap B_n^c)`

$$`\BP^*(E) \geq \sum_{i=1}^n \BP^*( E\cap A_{i})+ \BP^*( E\cap (\bigcup_{j=1}^{\infty} A_j) ^c)`

## $`\mathcal{M}` is Closed under *Countable* Unions of *Disjoint* Sets: II

- Letting $`n \to \infty`, we have:

  $`\BP^*( E) \geq \sum_{n} \BP^*( E\cap A_{n})+ \BP^*( E\cap (\bigcup_{n} A_n) ^c) \geq \BP^*( E\cap (\bigcup_n A_{n}) )+ \BP^*( E\cap (\bigcup_{n} A_n) ^c)`. Thus $`(\bigcup_{n} A_n) \in \mathcal{M}`

# $`\mathcal{M}` is a $`\sigma`-algebra
%%%
vertical := true
%%%

:::frame
*Lemma (2.3.14).* $`\mathcal{M}` is a $`\sigma`-algebra.
:::

## $`\mathcal{M}` is a $`\sigma`-algebra

- *Proof:* We only need to prove that $`\mathcal{M}` is closed under *countable* *not disjoint* unions. Let $`A_1, A_2,\ldots \in \mathcal{M}`. For each $`n`, define $`B_n=A_n\bigcap (\bigcup_{i=1}^{n-1} A_i)^c`.

## $`\mathcal{M}` is a $`\sigma`-algebra

- Since we already show that $`\mathcal{M}` is closed under complement, finite intersections/unions, $`B_n\in \mathcal{M}`.
- As $`B_n\bigcap B_m=\emptyset` for all $`n\neq m`, by the previously established result, $`\bigcup_n B_n \in \mathcal{M}`. However, $`\bigcup_n A_n=\bigcup_n B_n`, so $`\bigcup_n A_n \in \mathcal{M}`. Then $`\mathcal{M}` is closed under countable unions.

# $`\mathcal{J} \subseteq \mathcal{M}`
%%%
vertical := true
%%%

:::frame
*Lemma.* $`\mathcal{J}\subseteq \mathcal{M}`
:::

## $`\mathcal{J} \subseteq \mathcal{M}`

- *Proof:* We need to show that for any $`A\in \mathcal{J}`, $`\BP^*(A\cap E)+\BP^*(A^c\cap E)\leq \BP^*(E)` for all $`E \subseteq \Omega`.

## $`\mathcal{J} \subseteq \mathcal{M}`

- By the definition of outer measure and A.4.2, for any $`\varepsilon>0`, we can find $`B_1, B_2, \ldots \in\mathcal{J}` such that $`E\subseteq \bigcup_n B_n` and $`\sum_n \BP(B_n) < \BP^*(E)+\varepsilon`. Furthermore, by the definition of semialgebra, $`A^c=\bigcup_{k=1}^K J_k` where $`J_1,J_2,\ldots, J_k\in \mathcal{J}` are pairwise disjoint.

## $`\mathcal{J} \subseteq \mathcal{M}`

Thus:

$$`\BP^*(E\cap A)+\BP^*(E\cap A^c ) \leq \BP^*((\bigcup_n B_n)\cap A)+\BP^*((\bigcup_n B_n) \cap A^c)`

$$`=\BP^*( \bigcup_n (B_n \cap A) )+\BP^*((\bigcup_n B_n)\cap ( \bigcup_{k=1}^K J_k) )`

## $`\mathcal{J} \subseteq \mathcal{M}`

$$`\leq \sum_n \BP^*( B_n \cap A)+\sum_{n,k}\BP^*(B_n \cap J_k)=\sum_n \BP( B_n \cap A)+\sum_{n,k}\BP(B_n \cap J_k)`

$$`= \sum_n \left\{ \BP( B_n \cap A)+\sum_{k}\BP(B_n \cap J_k) \right\}\leq \sum_n \BP( B_n) < \BP^*(E)+\varepsilon`

## $`\mathcal{J} \subseteq \mathcal{M}`

- As $`\varepsilon` is an arbitrary constant, we can conclude that $`\BP^*(A\cap E)+\BP^*(A^c\cap E)\leq \BP^*(E)`. Thus $`A\in \mathcal{M}`, $`\mathcal{J}\subseteq \mathcal{M}`.

# Extension Theorem
%%%
vertical := true
%%%

:::frame
*Theorem (2.3.1).* The Extension Theorem. Let $`\mathcal{J}` be a semialgebra of subsets of $`\Omega`, $`\mathbf{P}` a function from $`\mathcal{J}` to $`[0,1]` with the following properties:

a) $`\mathbf{P} (\emptyset)=0, \mathbf{P}(\Omega)=1`.
:::

## Extension Theorem

:::frame
*Theorem, continued.*

b) $`\BP(\bigcup_{i=1}^k A_i)\geq \sum_{i=1}^k \BP(A_i)` whenever $`A_1,\ldots,A_k \in\mathcal{J}`, $`\bigcup_{i=1}^k A_i \in\mathcal{J}`, and $`A_1,\ldots,A_k` are pairwise disjoint (_finite superadditivity_).
:::

## Extension Theorem

:::frame
*Theorem, continued.*

c) $`\BP(A)\leq \sum_{n} \BP(A_n)` whenever $`A,A_1,\ldots,A_n, \ldots \in\mathcal{J}`, and $`A\subseteq \bigcup_{n} A_n` (_countable monotonicity_).

Then there is a $`\sigma`-algebra $`\mathcal{M} \supseteq \mathcal{J}` and a proper probability measure $`\BP^*` on $`\mathcal{M}` so that $`\BP^*(A)=\BP(A)` for all $`A\in \mathcal{J}`.
:::

# Application of Extension Theorem: Uniform Measure on $`[0,1]`
%%%
vertical := true
%%%

- To construct the uniform measure on $`[0,1]`, first we choose $`\mathcal{J}` as the collection of all intervals $`I` in $`[0,1]`, then we define $`\mathbf{P}` as $`\mathbf{P}(I)=` the length of $`I`.

## Application of Extension Theorem: Uniform Measure on $`[0,1]`

- Now it is easy to verify $`\mathcal{J}` is a semialgebra. If we can also verify $`\mathbf{P}` satisfies the conditions listed in the extension theorem, we can apply the extension theorem to show that we may extend $`\mathbf{P}` to the uniform measure $`\BP^*` over $`\mathcal{M}\supseteq \mathcal{J}`.

## Application of Extension Theorem: Uniform Measure on $`[0,1]`

- We have $`\mathbf{P} (\emptyset)=0` and $`\mathbf{P} ([0,1])=1`.

## Application of Extension Theorem: Uniform Measure on $`[0,1]`

- For finite superadditivity, we need to show: for disjoint intervals $`I_1,\ldots,I_k` whose union $`\bigcup_{i=1}^k I_i := I_0 = (a_0, b_0)` is also an interval, we have $`\BP(\bigcup_{i=1}^k I_i)\geq \sum_{i=1}^k \BP(I_i)`. Note that we can always reorder these intervals so that their end points (denoted by $`a_k, b_k`) satisfy:

  $`a_0=a_1\leq b_1=a_2 \leq b_2=\cdots =a_k\leq b_k=b_0`.

## Application of Extension Theorem: Uniform Measure on $`[0,1]`

- Then $`\sum_{i=1}^k P(I_i)=\sum_{i=1}^k (b_i-a_i)=b_k-a_1=b_0-a_0=P(I_0)`.

# Uniform Measure on $`[0,1]` (Exercise 2.4.3 a)
%%%
vertical := true
%%%

- For countable monotonicity: we should prove $`\BP(I)\leq \sum_{n} \BP(I_n)` whenever $`I,I_1,I_2,\ldots` are intervals and $`I \subseteq \bigcup_{i=1}^\infty I_i`. First, we prove for the finite case.

## Uniform Measure on $`[0,1]` (Exercise 2.4.3 a)

- Let us suppose $`\BP(I)\leq \sum_{i=1}^n \BP(I_i)` holds for $`n=k-1`. Then when $`n=k`, without loss of generality, we may assume that the length of $`I` is positive and $`a_k\leq b \leq b_k`. If $`a_k\leq a`, the result follows immediately.

## Uniform Measure on $`[0,1]` (Exercise 2.4.3 a)

- Otherwise, $`a<a_k\leq b\leq b_k`, then $`I\cap I_k^c` is still an interval and $`I\cap I_k^c \subseteq \bigcup_{i=1}^{k-1} I_i`, $`\BP(I\cap I_k^c)\leq \sum_{i=1}^{k-1} \BP(I_i)`.

## Uniform Measure on $`[0,1]` (Exercise 2.4.3 a)

- Thus, $`\BP(I \cap I_k^c)=a_k-a\geq a_k-a - (b_k - b)=\BP(I)-\BP(I_k)`, we have $`\BP(I)\leq \sum_{i=1}^k \BP(I_i)`.

# Uniform Measure on $`[0,1]` (Exercise 2.4.3 b)
%%%
vertical := true
%%%

- Let $`I, I_1, I_2, \ldots \in \mathcal{J}` and assume $`I := [a,b]` is closed, $`\{I_i\}_i` are all open and $`I \subseteq \bigcup_{i=1}^{\infty}I_i`. We want to show that $`\BP(I) \le \sum_{i\ge1}\BP(I_i)`.

## Uniform Measure on $`[0,1]` (Exercise 2.4.3 b)

- By the Heine-Borel Theorem, there exists $`\{I_{i_j}\}_{j=1}^n` such that $`I \subseteq \bigcup_{j=1}^{n} I_{i_j}`
- By finite monotonicity (the previous slide), $`\BP(I) \leq \sum_{j=1}^n \BP( I_{i_j} ) \le \sum_{i\ge1}\BP(I_i).`

# Uniform Measure on $`[0,1]` (Exercise 2.4.3 c)
%%%
vertical := true
%%%

- Let $`I, I_1, I_2, \ldots \in \mathcal{J}` and assume $`I \subseteq \bigcup_{i=1}^{\infty}I_i`. We want to show that $`\BP(I) \le \sum_{i\ge1}\BP(I_i)`. Here $`I` may not be closed, and the rest may not be open.

## Uniform Measure on $`[0,1]` (Exercise 2.4.3 c)

- Assume WLOG that the length of interval $`I` is positive. Pick any $`\varepsilon <(b-a)/2`. Then $`[a+\varepsilon, b-\varepsilon]` is closed and has positive length. Also, enlarge each $`I_k` to the open interval $`(a_k-\varepsilon/2^k, b_k+\varepsilon/2^k)`. Clearly $`[a_0+\varepsilon, b_0-\varepsilon] \subseteq \bigcup_{i=1}^{\infty} (a_i-\varepsilon/2^i, b_i+\varepsilon/2^i)`.

## Uniform Measure on $`[0,1]` (Exercise 2.4.3 c)

- By the previous slide, $`b-a - 2\varepsilon \leq \sum_{i \ge 1} (b_i - a_i + \varepsilon/2^{i-1}) = \sum_{i\ge1}\BP(I_i) + 2\varepsilon`
- As the choice of $`\varepsilon` is arbitrary, we have $`\BP(I) \leq \sum_{i=1}^{\infty} \BP(I_i)`.

# Lebesgue Measure
%%%
vertical := true
%%%

- The previous discussion allows us to apply the extension theorem to construct a probability triple $`(\Omega, \mathcal{M}, \BP^*)` over $`\Omega=[0,1]`. The $`\sigma`-algebra $`\mathcal{M}` contains all intervals and the probability measure of any interval with endpoints $`a,b` equals $`b-a`.

## Lebesgue Measure

- This probability triple is known as the uniform distribution or the *Lebesgue Measure*, often denoted by $`\lambda`. The set in $`\mathcal{M}` is called the *Lebesgue Measurable Sets*.
- On the other hand, the Borel $`\sigma`-algebra $`\mathcal{B}` is defined as smallest $`\sigma`-algebra that contains all the intervals $`\mathcal{J}` (denoted as $`\mathcal{B}=\sigma(\mathcal{J})`). Then $`\mathcal{B}` must be a subset of $`\mathcal{M}`.

## Lebesgue Measure

- The main difference between $`\mathcal{B}` and $`\mathcal{M}` is that $`\mathcal{M}` is complete but $`\mathcal{B}` is not. The completeness is defined as if $`A\in \mathcal{M}` and $`\BP^*(A)=0`, then any subset $`B` of $`A` must belong to $`\mathcal{M}` as well.

# Variation of Extension Theorem
%%%
vertical := true
%%%

- Here we provide an alternative formulation of the Extension Theorem.

:::frame
*Corollary (2.5.4).* In the original extension theorem, the finite superadditivity condition and the countable monotonicity condition of $`\mathbf{P}` can be replaced by the following countable additivity condition:

$`\BP(\bigcup_{n} A_n)= \sum_{n} \BP(A_n)` for disjoint $`A_1,A_2,\ldots \in\mathcal{J}` with $`\bigcup_{n} A_n \in\mathcal{J}`.
:::

## Variation of Extension Theorem

- *Proof:* We only need to show that the countable additivity implies both finite superadditivity and countable monotonicity.
- Finite superadditivity follows immediately, so we just need to worry about the countable monotonicity.

# Variation of Extension Theorem: continued (I)
%%%
vertical := true
%%%

- *Proof (continued):* To prove countable monotonicity based on finite additivity, we first prove a useful property of the semialgebra:

  _Property of Semialgebra_: If $`K_1, K_2,\ldots, K_m \in\mathcal{J}` are disjoint, then we can find $`J_1, J_2,\ldots, J_K \in \mathcal{J}` so that $`K_1, K_2,\ldots, K_m, J_1, J_2,\ldots, J_K` forms a partition of $`\Omega`.

## Variation of Extension Theorem: continued (I)

- $`K_1, K_2,\ldots, K_m, (\bigcup_{i=1}^m K_i)^c` forms a partition of $`\Omega`. Furthermore, $`(\bigcup_{i=1}^m K_i)^c= \bigcap_{i=1}^m K_i^c`, and according to the definition of semialgebra, each $`K_i^c` is the union of finite number of disjoint subsets of $`\mathcal{J}`. Here we denote $`K_i^c=\bigcup_{j=1}^{n_i} I_{ij}` where $`I_{ij} \in \mathcal{J}`, and $`\{I_{ij}: 1\leq j\leq n_i\}` are disjoint.

## Variation of Extension Theorem: continued (I)

- $`\bigcap_{i=1}^m K_i^c=\bigcap_{i=1}^m \bigcup_{j=1}^{n_i} I_{ij}= \bigcup_{f \in F, 1\leq f(i) \leq n_i} \bigcap_{i=1}^m I_{i, f(i)}`. By the second property of semialgebras, $`\bigcap_{i=1}^m I_{i, f(i)} \in \mathcal{J}`. Also notice that the union is disjoint.

## Variation of Extension Theorem: continued (I)

- Let $`K = |F|`, list out functions $`f_1, f_2, \ldots, f_K`, and define $`J_j := \bigcap_{i=1}^m I_{i, f_j(i)}`.
- Then $`\bigcap_{i=1}^m K_i^c=\bigcup_{j=1}^K J_j`, $`J_j \in \mathcal{J}` and $`K_1, K_2,\ldots, K_m, J_1, J_2,\ldots, J_K` forms a partition of $`\Omega`.

# Variation of Extension Theorem: continued (II)
%%%
vertical := true
%%%

- *Proof (continued):* Then we have the following statement:

  If $`K_1, K_2,\ldots, K_m \in\mathcal{J}` are disjoint and $`\bigcup_{i=1}^m K_i\subseteq B \in \mathcal{J}`, then $`\BP(B)\geq \sum_{i=1}^m \BP(K_i)`.

## Variation of Extension Theorem: continued (II)

- By the result in the previous slide, there exist $`\{J_j\}_{j=1}^K \in \mathcal{J}` such that $`K_1, K_2,\ldots, K_m, J_1,\ldots, J_K` forms a partition of $`\Omega`.

## Variation of Extension Theorem: continued (II)

- $`\BP(B)=\sum_{i=1}^m \BP(B\cap K_i)+ \sum_{j=1}^K \BP(B\cap J_j)\geq \sum_{i=1}^m \BP(B\cap K_i)=\sum_{i=1}^m \BP(K_i)`. The last equality follows from our countable additivity hypothesis.

# Variation of Extension Theorem: continued (III)
%%%
vertical := true
%%%

- *Proof (continued):* Now let $`A, A_1,A_2,\ldots \in \mathcal{J}` such that $`A \subseteq \bigcup_n A_n`. To prove countable monotonicity, we need to show $`\BP(A)\leq \sum_n \BP(A_n)`.

## Variation of Extension Theorem: continued (III)

- Define $`B_n:=A\bigcap A_n`, then $`B_n\in \mathcal{J}` and $`A=\bigcup_n B_n`,
- Define $`C_n:=B_n\bigcap (\bigcup_{i=1}^{n-1} B_{i})^c`, then $`C_1,C_2, \ldots` are disjoint and $`\bigcup_n B_n=\bigcup_n C_n = A`.

## Variation of Extension Theorem: continued (III)

- As $`(\bigcup_{i=1}^{n-1} B_{i})^c` can be represented as the unions of finite disjoint subsets from $`\mathcal{J}` and $`\mathcal{J}` is closed under intersection, we should also be able to represent $`C_n=\bigcup_{j=1}^{k_n} J_{nj}` where $`J_{nj}\in \mathcal{J}` are disjoint.

## Variation of Extension Theorem: continued (III)

- Consequently, $`\BP(A)=\BP(\bigcup_n B_n)=\BP(\bigcup_n C_n)=\BP(\bigcup_{n,j} J_{nj} )`. By the countable additivity, $`\BP(A)=\sum_{n,j} \BP(J_{nj} )=\sum_{n} (\sum_{j=1}^{k_n} \BP(J_{nj} ) )`.

## Variation of Extension Theorem: continued (III)

- By the result we derived from previous slide, $`\bigcup_{j=1}^{k_n} J_{nj}=C_n\subseteq B_n` implies $`\sum_{j=1}^{k_n} \BP(J_{nj})\leq \BP(B_n)`, and $`B_n\subseteq A_n` implies $`\BP(B_n)\leq \BP(A_n)`.
- $`\BP(A)=\sum_{n} (\sum_{j=1}^{k_n} \BP(J_{nj} ) ) \leq \sum_n \BP(B_n) \leq \sum_n \BP(A_n)`

# Extension Theorem
%%%
vertical := true
%%%

:::frame
*Theorem (The Extension Theorem).* Let $`\mathcal{J}` be a semialgebra of subsets of $`\Omega`, $`\mathbf{P}` a function from $`\mathcal{J}` to $`[0,1]` with the following properties:

a) $`\mathbf{P} (\emptyset)=0, \mathbf{P}(\Omega)=1`.
:::

## Extension Theorem

:::frame
*Theorem, continued.*

b) $`\BP(\bigcup_{i=1}^k A_i)\geq \sum_{i=1}^k \BP(A_i)` whenever $`A_1,\ldots,A_k \in\mathcal{J}`, $`\bigcup_{i=1}^k A_i \in\mathcal{J}`, and $`A_1,\ldots,A_k` are pairwise disjoint (_finite superadditivity_).
:::

## Extension Theorem

:::frame
*Theorem, continued.*

c) $`\BP(A)\leq \sum_{n} \BP(A_n)` whenever $`A,A_1,A_2,\ldots \in\mathcal{J}`, and $`A\subseteq \bigcup_{n} A_n` (_countable monotonicity_).

Then there is a $`\sigma`-algebra $`\mathcal{M} \supseteq \mathcal{J}` and a proper probability measure $`\BP^*` on $`\mathcal{M}` such that $`\BP^*(A)=\BP(A)` for all $`A\in \mathcal{J}`.
:::

# Variation of Extension Theorem
%%%
vertical := true
%%%

:::frame
*Proposition.* In the original extension theorem, the finite superadditivity condition and the countable monotonicity condition of $`\mathbf{P}` can be replaced by the following countable additivity condition:

$`\BP(\bigcup_{n} A_n)= \sum_{n} \BP(A_n)` for disjoint $`A_1,A_2,\ldots \in\mathcal{J}` with $`\bigcup_{n} A_n \in\mathcal{J}`.
:::

# Uniqueness of Extension Theorem
%%%
vertical := true
%%%

:::frame
*Theorem (Proposition 2.5.7).* Uniqueness of Extension. In the extension theorem (or variation), the extended probability measure $`\BP^*` over $`\mathcal{M}` is unique in the sense that:

For $`\sigma`-algebra $`\mathcal{F}` such that $`\mathcal{J} \subseteq \mathcal{F} \subseteq \mathcal{M}` and another probability measure $`\mathbf{Q}` over $`\mathcal{F}` such that $`\mathbf{Q}(A)=\BP(A)` for all $`A\in\mathcal{J}`. Then $`\mathbf{Q}(A)=\BP^*(A)` for all $`A\in\mathcal{F}`.
:::

## Uniqueness of Extension Theorem

- *Proof:* For any $`A\in\mathcal{F}`

$$`\begin{aligned}
\BP^*(A) & =\inf_{A_1,A_2,\ldots \in \mathcal{J}, A\subseteq \bigcup_i A_i} \sum_i \BP(A_i) =\inf_{A_1,A_2,\ldots \in \mathcal{J}, A\subseteq \bigcup_i A_i} \sum_i \mathbf{Q}(A_i) \\
&\geq \inf_{A_1,A_2,\ldots \in \mathcal{J}, A\subseteq \bigcup_i A_i} \mathbf{Q}\left( \bigcup_i A_i\right) \quad (\text{ countable subadditivity }) \\
&\geq \inf_{A_1,A_2\ldots, \in \mathcal{J}, A\subseteq \bigcup_i A_i} \mathbf{Q}(A) \quad (\text{ by monotonicity }) = \mathbf{Q}(A).
\end{aligned}`

# Uniqueness of Extension Theorem: continued
%%%
vertical := true
%%%

- *Proof (continued):* The previous derivation shows that $`\BP^*(A)\geq \mathbf{Q} (A)` for any $`A\in\mathcal{F}`. Similarly, $`\BP^*(A^c)\geq \mathbf{Q} (A^c)`. But as the probability of complement equals 1 minus the probability, we have $`\BP^*(A)\leq \mathbf{Q} (A)`, thus $`\BP^*(A)= \mathbf{Q} (A)`. The extension is unique over $`\mathcal{F}`.

## Uniqueness of Extension Theorem: continued

:::frame
*Corollary (Proposition 2.5.8).* Let $`\mathcal{J}` be a semi-algebra and $`\mathcal{F}` be the $`\sigma`-algebra generated by $`\mathcal{J}`. Let $`\mathbf{P}` and $`\mathbf{Q}` be two probability measures over $`\mathcal{F}`, such that $`\mathbf{P}(A)=\mathbf{Q} (A)` for any $`A\in\mathcal{J}`. Then $`\mathbf{P}(A)=\mathbf{Q} (A)` for any $`A\in\mathcal{F}`.
:::

## Uniqueness of Extension Theorem: continued

:::frame
*Corollary (2.5.9).* Let $`\mathbf{P}` and $`\mathbf{Q}` be two probability measures over $`\mathcal{B}`, the collection of Borel sets, such that $`\mathbf{P}((-\infty, x])=\mathbf{Q} ((\infty,x])` for any $`x\in \mathbf{R}`. Then $`\mathbf{P}(A)=\mathbf{Q} (A)` for any $`A\in\mathcal{B}`.
:::

# Tossing an Infinite Number of Coins
%%%
vertical := true
%%%

- The sample space of tossing a fair coin an infinite number of times can be denoted as: $`\Omega=\{(r_1, r_2, r_3,\ldots): r_i=0 \text{ or } 1\}`.

## Tossing an Infinite Number of Coins

- Each outcome in this sample space consists of an infinite number of tosses, and each toss equals 0 or 1 with probability 0.5. Then intuitively the probability of each outcome should be 0. However, just as "the probability of $`X=x` should equal 0 if $`X\sim Unif`", this result does not help us much in understanding this particular sample space.

## Tossing an Infinite Number of Coins

- Denote $`A_{a_1a_2\ldots a_n}` ($`a_i= 0 \text{ or } 1`) as the event that the results of the first $`n` tosses are exactly $`a_1,a_2, \ldots, a_n`, then the collection $`\mathcal{J}=\{A_{a_1a_2\ldots a_n}: n\in \mathbf{N}, a_i= 0 \text{ or } 1 \} \bigcup \{\emptyset, \Omega\}` is a semi-algebra. The probability function $`\BP` over $`\mathcal{J}` can be defined as $`\BP(A_{a_1a_2\ldots a_n})=1/2^n`. And we can verify that $`\BP` satisfies the variation of extension theorem.

## Tossing an Infinite Number of Coins

- By the extension theorem, we may extend both $`\mathcal{J}` and $`\BP` to a proper probability triple.
- This probability triple is actually equivalent to the uniform measure (Lebesgue Measure) as each $`x\in [0,1]` can be represented as: $`x=\sum_{k=1}^{\infty} \frac{a_k}{2^k}` in a binary representation.

# Product Measure
%%%
vertical := true
%%%

- The extension theorem is not limited to one-dimensional sample spaces. We just used it on infinite-dimensional coin-flip spaces, and we can also use it to define a uniform measure over $`[0,1]\times [0,1]`.

## Product Measure

- We may construct the semi-algebra as the collection of all the rectangles (may be closed or open on any of the four borders), and define $`\BP` as the area of any rectangle. We then verify the conditions of the extension theorem as we had done for the uniform measure over $`[0,1]` and apply the extension theorem to construct a probability triple.

# Product Measure: continued
%%%
vertical := true
%%%

- Suppose we have two probability measures $`(\Omega_1, \mathcal{F}_1, \BP_1)` and $`(\Omega_2, \mathcal{F}_2, \BP_2)`. To define a probability measure over $`\Omega_1\times\Omega_2`, we may choose $`\mathcal{J}` as:

$$`\mathcal{J}=\{A\times B: A\in \mathcal{F}_1, B\in \mathcal{F}_2\}`

  and define $`\BP(A\times B)=\BP(A)\times \BP(B)`.

## Product Measure: continued

- It is quite easy to verify that $`\mathcal{J}` is a semi-algebra.
- We will show that $`\BP(A\times B)` is countably additive later. Then we may apply the extension theorem to show that it would be possible to construct a product measure based on two marginal measures.

# Uniqueness of Extension Theorem: continued
%%%
vertical := true
%%%

:::frame
*Corollary.* Let $`\mathcal{J}` be a semi-algebra and $`\mathcal{F}` be the $`\sigma`-algebra generated by $`\mathcal{J}`. Let $`\mathbf{P}` and $`\mathbf{Q}` be two probability measures over $`\mathcal{F}`, so that $`\mathbf{P}(A)=\mathbf{Q} (A)` for any $`A\in\mathcal{J}`. Then $`\mathbf{P}(A)=\mathbf{Q} (A)` for any $`A\in\mathcal{F}`.
:::

## Uniqueness of Extension Theorem: continued

:::frame
*Corollary.* Let $`\mathbf{P}` and $`\mathbf{Q}` be two probability measures over $`\mathcal{B}`, the collection of Borel sets, so that $`\mathbf{P}((-\infty, x])=\mathbf{Q} ((\infty,x])` for any $`x\in \mathbf{R}`. Then $`\mathbf{P}(A)=\mathbf{Q} (A)` for any $`A\in\mathcal{B}`.
:::
