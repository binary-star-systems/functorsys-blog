---
title: Settling Simpson's conjecture
published: 2026-12-13
author: Youwen Wu
description: A landmark result in higher category theory
---

#import "@preview/html-shim:0.1.0": *

#show: html-shim

A few days ago we resolved
#link("https://ncatlab.org/nlab/show/Simpson's+conjecture")[Simpson's
  conjecture], an
#link("https://ncatlab.org/nlab/show/open+problems+in+category+theory")[open
  problem in category theory], posed in 1998. This is a landmark problem in
higher category theory. The result was obtained over \~20 hours with around 3.5
billion GPT-6.3 Astra tokens (roughly US\$100,000 in API pricing).

We settle the conjecture unconditionally for all finite $n$ and also two infinite
dimensional constructions. For $n$-categories, the case of $n = 1, 2$ is known in
the positive. We obtain a novel, positive result for $n = 3, 4$. We give a
counterexample to the conjecture for all $n >= 5$ as well as in the infinite
dimensional cases.

Proofs check out in approx. 250k lines of code in Lean 4 with comparator,
con-leche, and con-ron. Note that the formalization rebuilt the entirety of its
category theoretic machinery from scratch without mathlib. I have no idea why
the clanker decided to do this. A migration to mathlib definitions is underway
and mostly complete, but I ran out of weekly usage. Will probably be uploaded
here next week.

Writeup and formal proofs are in
#link("https://code.functor.systems/youwen/simpsons-conjecture")[this
  repository.]
