# Dependent types in mathematics

As a kid, I really loved the foundations of mathematics.
I was building my own arithmetic from scratch, where every step would have to be formally checked.
Then I read Bourbaki's *Theory of Sets*.
I read Kleene's *Mathematical Logic*.
I tried to build my own theory,
then several times started writing programs for it.
Yes, back then I couldn't find anything on the internet saying that Isabelle existed,
that smart people had long since developed foundational approaches based on type theory and category theory.
I was Robinson Crusoe, no... even worse...
He knew civilization existed, even though he was cut off from it.
And I lived right inside it, but couldn't write a proper search query.

And at last my idiot childhood dreams began to come true.
Dependently typed programming languages, my hobby, make it possible to build and check any theory.
And this hobby is what I want to share.

Surely everyone has heard that the Riemann Hypothesis was proved in the Lean programming language.
Yes, almost everything in mathematics can be proved in dependently typed programming languages.
But how?
The goal of this article is to show it by example.

We'll give all proofs in three languages: Agda, Lean, Rocq.
Agda is the most pedantic, Lean is evolving the fastest, Rocq is the classic.
This will let us look at the subject from several sides.
And every time I compare Agda and Lean,
or C and C++, I immediately recall a joke:

"Say, Cousin! What's that lamp a-burnin' in your one window all night? Wastin' good oil, ye are!"
"Why, Cousin, ain't ye heard? All Lunnon does its lovin' with the lamp lit!"
Next day:
"Cousin! I seen your lamp a-burnin' all night too… So ye tried it? How was it?"
"Oh, Cousin, bless ye for that. Worth every drop o' oil! Ye can see everything! Bubbies — lawks! Rump — lawks! And the young'uns, all seven of 'em — front-row seats!"

So, just as in C everything is in plain sight, nothing hidden under the covers of RAII, implicit conversions and type inference,
Agda likewise shows the naked proof in full light, in every detail.

Well then, let's go.

## Booleans

### The Boolean type

It's natural to start with a data type that we'll call `𝔅𝔬𝔬𝔩`.
Exactly so, in Gothic letters, so we can tell what we build from scratch and what we take from the environment.
It's a simple enumeration (enum) that contains just two values, `𝔱𝔯𝔲𝔢` and `𝔣𝔞𝔩𝔰𝔢`.
Let's write this down in all three languages:

Agda:
```agda
data 𝔅𝔬𝔬𝔩 : Set where
  𝔱𝔯𝔲𝔢  : 𝔅𝔬𝔬𝔩
  𝔣𝔞𝔩𝔰𝔢 : 𝔅𝔬𝔬𝔩
```

Lean:
```lean
inductive 𝔅𝔬𝔬𝔩 where
  | 𝔱𝔯𝔲𝔢
  | 𝔣𝔞𝔩𝔰𝔢
```

Rocq:
```coq
Inductive 𝔅𝔬𝔬𝔩 :=
  | 𝔱𝔯𝔲𝔢
  | 𝔣𝔞𝔩𝔰𝔢.
```

Well... almost identical, only minor differences.
Agda is the most pedantic, we have to state that `𝔅𝔬𝔬𝔩` is an inhabitant of the type `Set`.
`Set` is the type of all types.
And I've already lied.
A type of all types is impossible in mathematics, just like a set of all sets.
That's Russell's paradox, and its analogue for types is called Girard's paradox.
More precisely, `Set` is the type of all types of level zero, that is, the lowest universe.
In fact, all types form an infinite hierarchy, like the natural numbers.
It's called the hierarchy of levels or the hierarchy of universes.
This hierarchy goes off to infinity just like the natural numbers.
Sometimes you have to worry about it, but in this article we won't climb above the lowest universe.
That's why only in Agda did we specify that we mean the lowest universe, for all the others it's the default.

Also, in Agda we specified the type of each element of the enumeration.
Yes, this may look like overkill.
Honestly, it kind of is.
It's a nod to GADTs: if our type depended on some parameters, here we could specify exactly which type we get as output.
For Lean and Rocq this is the default.
We see how deep it all goes, since even for the simplest enumeration we've had to give so many explanations.
But nothing can stop us!

### Negation

We have a type, but by itself it's boring.
Let's add the first function, negation `𝔫𝔬𝔱`.
We define it in the simplest way, as a truth table: for each value we write the result.

Agda:
```agda
𝔫𝔬𝔱 : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
𝔫𝔬𝔱 𝔱𝔯𝔲𝔢  = 𝔣𝔞𝔩𝔰𝔢
𝔫𝔬𝔱 𝔣𝔞𝔩𝔰𝔢 = 𝔱𝔯𝔲𝔢
```

Lean:
```lean
def 𝔫𝔬𝔱 : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
  | .𝔱𝔯𝔲𝔢  => .𝔣𝔞𝔩𝔰𝔢
  | .𝔣𝔞𝔩𝔰𝔢 => .𝔱𝔯𝔲𝔢
```

Rocq:
```coq
Definition 𝔫𝔬𝔱 (b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 :=
  match b with
  | 𝔱𝔯𝔲𝔢  => 𝔣𝔞𝔩𝔰𝔢
  | 𝔣𝔞𝔩𝔰𝔢 => 𝔱𝔯𝔲𝔢
  end.
```

Everywhere it's pattern matching: we take apart which constructor built the argument, and give an answer for each case.
Agda writes it as a system of equations, almost like in a textbook.
Rocq uses an explicit `match ... end`.
Lean is in between, and the dot before `.𝔱𝔯𝔲𝔢` means "a constructor of the expected type", the full name being `𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢`.
The compiler will also check that we've covered all the cases: if we forget `𝔣𝔞𝔩𝔰𝔢`, we get an error, not a silent `None`.

Ok, we have the function `𝔫𝔬𝔱`
We understand that 𝔫𝔬𝔱 (𝔫𝔬𝔱 _a_) = _a_
It's a valid mathematical formula for our definitions
But we need to prove it with dependent types.
How is that done?
What are we missing.

Theorem: for any value _a_ of type 𝔅𝔬𝔬𝔩, 𝔫𝔬𝔱 (𝔫𝔬𝔱 _a_) = _a_ always holds

### Equality

We need to state it
We're missing equality.
We could define equality for the type `𝔅𝔬𝔬𝔩` by writing a special function

```agda
_≡ᵇ_ : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
𝔣𝔞𝔩𝔰𝔢 ≡ᵇ 𝔣𝔞𝔩𝔰𝔢 = 𝔱𝔯𝔲𝔢
...
```

Why we write the superscript `ᵇ` we'll find out a bit later.
But then we'd need to prove that `𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ᵇ a` is always `𝔱𝔯𝔲𝔢`
Yes, those who read the [previous article](https://github.com/mustitz/blabber/blob/master/articles/2611-dep-types/main.en.md) may recall that for expressions that must always be `𝔱𝔯𝔲𝔢` we had the type `So`
That's a possible option here too, but...
Drawbacks: we'd have to write a `≡ᵇ` function for every type, there's no guarantee we won't make a mistake, and for some types, such as functions, such a function can't even be written
So let's try going another way

So, in dependently typed programming languages any statement is a data type.
Remember that statements can be false or true.
If a statement is false, then it's a `Void` type, a type that contains no values.
And don't confuse it with `void` in C-like languages, where `void` is more like `unit`, a type with one value.
And if a statement is true, then this type must contain evidence that this is indeed so.

That's how we arrive at the idea of the type `≡`
Which depends on two values `a` and `b`
And contains evidence that `a` equals `b`

Once more, because this is a new concept and not a very clear one.
If a statement is false, then it's a type without values.
`1 ≡ 2`
This type contains no values at all.
So if a function takes an argument of this type, there's no way we can ever call it.
Which is exactly what we need, it's a precondition

If `1 ≡ 1`, then there must be at least one value

Ok, the goal is more or less clear now.
Now we need to define the type itself

It's done roughly like this

```agda
data _≡_ {A : Set} (x : A) : A → Set where
  𝔯𝔢𝔣𝔩 : x ≡ x
```

Looks like magic. But let's try to figure it out

The type is named `_≡_`
We could have called it `Equivalence`
Then we'd write it as `Equivalence 1 1`
Here we use an infix operator

Next...

Essentially, our function has to take
`{A : Set} → A → A → Set`
That is, we get some type, two values of that type, and return a new type.
And yes, you can write it like that too, but we'll choose a different notation.
Remember currying
A function of three arguments can be seen as a function that takes two arguments and returns a function of one.
And here it really works.
We take the type `A`, the value `x`, and return a function that assigns a type to every value of the second argument.

![Table of types x ≡ y](eq.en.png)

An argument not equal to `x` gets our `Void`
An argument equal to `x` gets a type with a single value, which we'll call `𝔯𝔢𝔣𝔩`, from the word reflexivity
Truth be told, it's not exactly `Void`, it's more correct to say an empty type, formally different but isomorphic to `Void`.

Like in the joke

A mathematician learned that his colleague had become religious
He asks him: "Is it true that you believe in one God?"
The other replies:
"What nonsense! Of course not! But all gods are isomorphic!"

And the second line is the definition of exactly such a function
The type has a single constructor `𝔯𝔢𝔣𝔩`.
Which can be used only when `x ≡ x`
That is, the first and second arguments coincide
Under the hood there's actually a system of equations, and solving it is called unification.
When Agda expects a value of type `x ≡ y`
And sees `𝔯𝔢𝔣𝔩`, it matches the expected argument type `x ≡ y` against `x ≡ x` from `𝔯𝔢𝔣𝔩`
From which it checks that `x` and `y` are one and the same

Next, a bit of technicalities
```agda
infix 4 _≡_
```

This is the precedence of our operator.

Let's play around a bit...
Let's start simple.
```agda
test-eq₁ : 𝔱𝔯𝔲𝔢 ≡ 𝔱𝔯𝔲𝔢 → 𝔣𝔞𝔩𝔰𝔢 ≡ 𝔣𝔞𝔩𝔰𝔢
test-eq₁ 𝔯𝔢𝔣𝔩 = 𝔯𝔢𝔣𝔩
```

The function takes a value of a type that consists of one value,
and returns a value of a type that also has one value.
Not much of a choice.
Well, no choice at all?
You could write `test-eq₁ _ = 𝔯𝔢𝔣𝔩`, since nothing depends on the argument.

```agda
test-eq₂ : 𝔱𝔯𝔲𝔢 ≡ 𝔱𝔯𝔲𝔢 → 𝔣𝔞𝔩𝔰𝔢 ≡ 𝔱𝔯𝔲𝔢
test-eq₂ 𝔯𝔢𝔣𝔩 = ?
```

And here we're stuck.
What do we put in place of the question mark?
`𝔯𝔢𝔣𝔩` won't do, because Agda can't match `𝔣𝔞𝔩𝔰𝔢 ≡ 𝔱𝔯𝔲𝔢` against `x ≡ x`.
And apart from `𝔯𝔢𝔣𝔩` there's nothing.
The attempt to prove a false theorem failed.
And that's a good thing.

```agda
test-eq₃ : 𝔱𝔯𝔲𝔢 ≡ 𝔣𝔞𝔩𝔰𝔢 → 𝔣𝔞𝔩𝔰𝔢 ≡ 𝔣𝔞𝔩𝔰𝔢
test-eq₃ _ = 𝔯𝔢𝔣𝔩
```

Easy to write, but you'll never manage to call it.
Because constructing a value of type `𝔱𝔯𝔲𝔢 ≡ 𝔣𝔞𝔩𝔰𝔢` is impossible.

And now the most interesting one.

```agda
test-eq₄ : 𝔱𝔯𝔲𝔢 ≡ 𝔣𝔞𝔩𝔰𝔢 → 𝔣𝔞𝔩𝔰𝔢 ≡ 𝔱𝔯𝔲𝔢
test-eq₄ ()
```

It looks like the `test-eq₂` case, where we have to write the function's result and can't.
But nope!
We don't even need to write it.
Empty parentheses are the absurd pattern.
We put them where the argument is an empty type.
Agda will make sure that `𝔱𝔯𝔲𝔢 ≡ 𝔣𝔞𝔩𝔰𝔢` really is empty, and that will satisfy it.
If it can't be called, why worry about the result?

"Kitten pies, they be. Ye bite 'em, and they mew!"

Ok, welcome back, everyone
Those who dove into this thicket
Those who looked around
And those who fled in horror
This is a subtle point, but from here on it gets easier

We've made one definition of `≡`.
If this can be done at all, there must be a choice.
Yes, in Agda you can explore different models:
sets (with K), groupoids (without K), ∞-groupoids (HoTT, cubical), setoids.
But this is of interest only to a narrow circle of specialists in type theory and the foundations of mathematics.
Still, there can be several definitions, so we have to tell the compiler which one to use as equality for `rewrite`.
This is done with the following pragma:

```agda
{-# BUILTIN EQUALITY _≡_ #-}
```

Lean took the path of simplification: it adopted the option that meets the needs of the majority,
at the cost of making HoTT and univalence impossible there in principle.
So there it's a built-in type with no choice,
which the compiler will use automatically on its own.
You can define your own, but you can't replace the built-in one with it.
Rocq is somewhere in between.
But let's not worry about the complexities, on to our first proof!

### Proof of double negation

First, let's try to state and prove it in words, like in old textbooks.
**Theorem** For any value _a_ of type 𝔅𝔬𝔬𝔩 the following equality holds
𝔫𝔬𝔱 (𝔫𝔬𝔱 _a_) = _a_

I think this is clear.
Let's try writing it in dependently typed programming languages.
Function declarations correspond to theorems, function bodies are proofs.
A proof is the object itself: a value of a type, a function body, something that can be passed as an argument and that the compiler checks.
Proving is the process by which we obtain that proof: on paper, in our head, or, as we'll see later, with tactics.
For this theorem the signature of the corresponding function will be

Agda:
```agda
𝔫𝔬𝔱-𝔫𝔬𝔱 : (a : 𝔅𝔬𝔬𝔩) → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ a
```

There's not much to take apart here.
Our theorem is the function 𝔫𝔬𝔱-𝔫𝔬𝔱.
"For any" is just an argument of the corresponding type.
And the function returns, as we already know, a data type.
If we can write the body of this function, then the corresponding mathematical theorem holds.

By the way, Agda lets you write the function signature more mathematically, with a quantifier:
```agda
𝔫𝔬𝔱-𝔫𝔬𝔱′ : ∀ (a : 𝔅𝔬𝔬𝔩) → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ a
```

or even without specifying the type of `a`, which will be inferred from usage:
```agda
𝔫𝔬𝔱-𝔫𝔬𝔱′′ : ∀ a → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ a
```

It's all syntactic sugar, a more mathematical way of writing arguments.
Ok, what about the other languages?

Lean:
```lean
theorem 𝔫𝔬𝔱_𝔫𝔬𝔱 : (a : 𝔅𝔬𝔬𝔩) → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a
```

here we even see a special keyword `theorem`.
You can write `def` too, it will compile.
A theorem is just a function that returns a `Prop`, plus a few technical differences that it's too early to talk about.
And `Prop` is the type of types that are regarded specifically as statements.
Empty when the statement is false, and non-empty when it's true.

And again, this can be written more mathematically, with a quantifier:

```lean
theorem 𝔫𝔬𝔱_𝔫𝔬𝔱' : ∀ (a : 𝔅𝔬𝔬𝔩), 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a
```

or, similarly, without the type:

```lean
theorem 𝔫𝔬𝔱_𝔫𝔬𝔱'' : ∀ a, 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a
```

Now Rocq, there are three different syntaxes there too, a complete analogy:

```rocq
Theorem 𝔫𝔬𝔱_𝔫𝔬𝔱 (a : 𝔅𝔬𝔬𝔩) : 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a.
Theorem 𝔫𝔬𝔱_𝔫𝔬𝔱' : forall a : 𝔅𝔬𝔬𝔩, 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a.
Theorem 𝔫𝔬𝔱_𝔫𝔬𝔱'' : forall a, 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a.
```

Now the most interesting part, the proof.
First, let's try in words:

**Theorem** For any value _a_ of type 𝔅𝔬𝔬𝔩 the following equality holds
𝔫𝔬𝔱 (𝔫𝔬𝔱 _a_) = _a_
▷ **Proof**
Let _a_ be an arbitrary variable of type 𝔅𝔬𝔬𝔩.
By definition, it can take only two values: 𝔱𝔯𝔲𝔢 and 𝔣𝔞𝔩𝔰𝔢.
Consider the case where _a_=𝔱𝔯𝔲𝔢: 𝔫𝔬𝔱 (𝔫𝔬𝔱 _a_) = 𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔱𝔯𝔲𝔢) = 𝔫𝔬𝔱 𝔣𝔞𝔩𝔰𝔢 = 𝔱𝔯𝔲𝔢 = _a_
Consider the case where _a_=𝔣𝔞𝔩𝔰𝔢: 𝔫𝔬𝔱 (𝔫𝔬𝔱 _a_) = 𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔣𝔞𝔩𝔰𝔢) = 𝔫𝔬𝔱 𝔱𝔯𝔲𝔢 = 𝔣𝔞𝔩𝔰𝔢 = _a_.
We see that in both cases 𝔫𝔬𝔱 (𝔫𝔬𝔱 _a_) = _a_.
◂

It seems there can't be any questions here.
The line 𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔱𝔯𝔲𝔢) = 𝔫𝔬𝔱 𝔣𝔞𝔩𝔰𝔢 = 𝔱𝔯𝔲𝔢 is a direct evaluation of the function.
The 𝔣𝔞𝔩𝔰𝔢 case is analogous.
In Agda our proof will be

```agda
𝔫𝔬𝔱-𝔫𝔬𝔱 : (a : 𝔅𝔬𝔬𝔩) → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ a
𝔫𝔬𝔱-𝔫𝔬𝔱 𝔱𝔯𝔲𝔢  = 𝔯𝔢𝔣𝔩
𝔫𝔬𝔱-𝔫𝔬𝔱 𝔣𝔞𝔩𝔰𝔢 = 𝔯𝔢𝔣𝔩
```

This compiles just fine, and since it compiles, the theorem is proved!
All that's left is to take the proof apart.
We see case analysis.
Pattern matching is exactly the analysis of all possible cases.
We consider `𝔱𝔯𝔲𝔢` and `𝔣𝔞𝔩𝔰𝔢` separately.
Let's look at the branch where `a`=`𝔱𝔯𝔲𝔢`
The theorem returns `𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ a`, which in this case becomes
`𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔱𝔯𝔲𝔢) ≡ 𝔱𝔯𝔲𝔢`
This can be computed directly, so it becomes `𝔱𝔯𝔲𝔢 ≡ 𝔱𝔯𝔲𝔢`
Which has the form `x ≡ x`, exactly what `𝔯𝔢𝔣𝔩` requires!
So type checking passes, and the code compiles.
The `𝔣𝔞𝔩𝔰𝔢` branch is completely analogous.

The first thought that comes to mind is whether this proof can be simplified.
Indeed, we have two identical branches.
Why not merge them?
In ordinary programming languages you're so tempted to merge both paths and write

```agda
𝔫𝔬𝔱-𝔫𝔬𝔱 : (a : 𝔅𝔬𝔬𝔩) → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ a
𝔫𝔬𝔱-𝔫𝔬𝔱 a = 𝔯𝔢𝔣𝔩
```

Nope, that won't work.
We get

```
/home/nxmu/sandbox/agda/Math.agda:17.13-17: error: [UnequalTerms]
𝔫𝔬𝔱 (𝔫𝔬𝔱 a) != a of type 𝔅𝔬𝔬𝔩
when checking that the expression 𝔯𝔢𝔣𝔩 has type 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ a
```

Without pattern matching we don't know what `a` equals.
And if so, the compiler can compute neither `𝔫𝔬𝔱 a` nor `𝔫𝔬𝔱 (𝔫𝔬𝔱 a)`, nor prove that `𝔫𝔬𝔱 (𝔫𝔬𝔱 a) ≡ a`.
Pattern matching corresponds one-to-one to a human proof by case analysis.

We'd run into the same problem if we tried to write something like
`if a = 𝔱𝔯𝔲𝔢 then 𝔯𝔢𝔣𝔩 else 𝔯𝔢𝔣𝔩`.
Here too, even after checking `a = 𝔱𝔯𝔲𝔢`, Agda would quickly forget it and couldn't simplify `𝔫𝔬𝔱 (𝔫𝔬𝔱 a)`.
Not to mention that in the `else` branch we'd have to derive `a = 𝔣𝔞𝔩𝔰𝔢` from `a != 𝔱𝔯𝔲𝔢`.
Yes, there are ways around this, but that's a topic for another time.

Ok, and what about Lean?
Here's what:

```lean
theorem 𝔫𝔬𝔱_𝔫𝔬𝔱 : (a : 𝔅𝔬𝔬𝔩) → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a
  | .𝔱𝔯𝔲𝔢  => rfl
  | .𝔣𝔞𝔩𝔰𝔢 => rfl
```

The proof is completely analogous, but...
First, what is a proof?
It's a function body that passes compilation.
We never intend to run this function.
We don't intend to optimize it, and so on.
We only need to write it.

Second, in such a function it's often very hard to keep track of the internal state.
In C++ you can launch `gdb`, set a breakpoint and see how, what and why things work.
There's no such option here, and even simple proofs can be very convoluted.

Third, proof bodies are often built from the same patterns,
so it would be nice to add some automation.
This is exactly what motivated the tactic language, where we enter commands step by step,
which the compiler later turns into the function's text.
This is the usual way of writing proofs in Lean and Rocq.

Using tactics, our proof is written like this:

```lean
theorem 𝔫𝔬𝔱_𝔫𝔬𝔱' : ∀ (a : 𝔅𝔬𝔬𝔩), 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a := by
  intro a
  cases a
  · rfl
  · rfl
```

How does it work?
If you open the IDE and put the cursor after `by`, you'll see the following information:

```
⊢ ∀ (a : 𝔅𝔬𝔬𝔩), 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a
```

The ⊢ symbol means "to prove".
After it comes what exactly needs to be proved, the text of our theorem.
There's also a context, but for now it's empty.
Then we can write tactics, they'll change our context and goal until the goal is achieved.
At that point the proof is complete.

What's our human proof?
Let `a` be an arbitrary variable of type `𝔅𝔬𝔬𝔩`
This phrase corresponds to the first tactic, `intro a`
It means: remove the first argument from the list (that's `a : 𝔅𝔬𝔬𝔩`) and add it to the context.
Yes, it's a bit tautological, but sometimes the name `a` may already be taken, so in general the ability to rename is useful.
After executing this command we get a new context and a new goal:

```
a : 𝔅𝔬𝔬𝔩
⊢ 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a
```

Now `a` is part of the context, and we see its type.
And we see that what we need to prove has become a bit simpler, no more ∀

Next, let's consider separately all the values `a` can take
That's the `cases a` tactic
After which we'll see:

```
▼ 2 goals
case 𝔱𝔯𝔲𝔢
⊢ 𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢

case 𝔣𝔞𝔩𝔰𝔢
⊢ 𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔅𝔬𝔬𝔩.𝔣𝔞𝔩𝔰𝔢) = 𝔅𝔬𝔬𝔩.𝔣𝔞𝔩𝔰𝔢
```

So, we had one goal, and now there are two!
No surprise: we need to prove `𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a` the first time when `a` is `𝔱𝔯𝔲𝔢`, that's what the header `case 𝔱𝔯𝔲𝔢` says.
Similarly, there's `case 𝔣𝔞𝔩𝔰𝔢`

Next comes a dot, which means "focus on the next goal".
After which we'll see

```
case 𝔱𝔯𝔲𝔢
⊢ 𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢
```

Voilà, we need to prove something that can be computed!
That's exactly what the `rfl` tactic does: compute and confirm the equality.
At the end we see

```
Goals accomplished 🎉
```

Goal achieved!

Next a dot again, we focus on the next goal.

```
case 𝔣𝔞𝔩𝔰𝔢
⊢ 𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔅𝔬𝔬𝔩.𝔣𝔞𝔩𝔰𝔢) = 𝔅𝔬𝔬𝔩.𝔣𝔞𝔩𝔰𝔢
```

And again `rfl` closes this goal:

```
Goals accomplished 🎉
```

That's it, the theorem is proved, time to go have a coffee.

![Goal tree for 𝔫𝔬𝔱-𝔫𝔬𝔱](goals.en.png)

Back?
Still bugged by what Lean actually generated?
Run the command

```lean
#print 𝔫𝔬𝔱_𝔫𝔬𝔱'
```

And you'll see...

```
▼ expected type (19:8-19:22)
⊢ ∀ (a : 𝔅𝔬𝔬𝔩), 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a

▼ 19:1-19:7: information:
theorem 𝔫𝔬𝔱_𝔫𝔬𝔱' : ∀ (a : 𝔅𝔬𝔬𝔩), 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a :=
fun a =>
  𝔅𝔬𝔬𝔩.casesOn (motive := fun t => a = t → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a) a (fun h => Eq.symm h ▸
    Eq.refl (𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢)))
    (fun h => Eq.symm h ▸ Eq.refl (𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔅𝔬𝔬𝔩.𝔣𝔞𝔩𝔰𝔢))) (Eq.refl a)
```

You'd have been better off not seeing that!
Tactics are made quite general, so they add a lot of boilerplate,
so you can't make sense of it without a stiff drink.
But we don't need to, it's enough for us that the function body exists and the theorem is proved,
and we don't care what its cyclomatic complexity is.

Tactics are Lean's killer feature, although they first appeared in Coq.
They perfectly match how a mathematician reasons during a proof.
They show the current state and the details.
They let you automate parts.

Yes, in Agda you can also leave holes and then look into them to understand what's going on, but...
You still feel rather limited, and there's a bit more editing.

Only Rocq is left:

```coq
Theorem 𝔫𝔬𝔱_𝔫𝔬𝔱 (a : 𝔅𝔬𝔬𝔩) : 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a.
Proof.
  destruct a.
  + reflexivity.
  + reflexivity.
Qed.

Theorem 𝔫𝔬𝔱_𝔫𝔬𝔱' : forall a : 𝔅𝔬𝔬𝔩, 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a.
Proof.
  intro a.
  destruct a.
  + reflexivity.
  + reflexivity.
Qed.

Theorem 𝔫𝔬𝔱_𝔫𝔬𝔱'' : forall a, 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a.
Proof.
  intro a.
  destruct a.
  + reflexivity.
  + reflexivity.
Qed.
```

What do we see here?
Everything is analogous.
Only `forall` behaves differently: for ordinary variables `intro` happens automatically
For those bound by a quantifier, nope.
`cases` is called `destruct`, and it can easily handle even a variable under a quantifier without `intro`.
`rfl` goes by its full name, `reflexivity`
And the style itself is quite academic, more reminiscent of Ada/Pascal,
whereas Lean offers a terse, symbol-heavy style that for some reason reminds me of C.

Say, for the theorem `𝔫𝔬𝔱_𝔫𝔬𝔱` the state at the beginning will be:

```
1 subgoal

a : 𝔅𝔬𝔬𝔩

========================= (1 / 1)

𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a
```

After executing `destruct a.` we get

```
2 subgoals

========================= (1 / 2)

𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔱𝔯𝔲𝔢) = 𝔱𝔯𝔲𝔢

========================= (2 / 2)

𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔣𝔞𝔩𝔰𝔢) = 𝔣𝔞𝔩𝔰𝔢
```

After `+` it'll be

```
1 subgoal
(1 unfocused at this level)


========================= (1 / 1)

𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔱𝔯𝔲𝔢) = 𝔱𝔯𝔲𝔢
```

After `reflexivity`:

```
0 subgoals
(1 unfocused at this level)

Next goal (use bullet '+'):

𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔣𝔞𝔩𝔰𝔢) = 𝔣𝔞𝔩𝔰𝔢
```

Next

```
1 subgoal

========================= (1 / 1)

𝔫𝔬𝔱 (𝔫𝔬𝔱 𝔣𝔞𝔩𝔰𝔢) = 𝔣𝔞𝔩𝔰𝔢
```

Next

```
0 subgoals

All goals completed.
```

And after `Qed`, the end of the proof, we'll see
```
No goals.
```

Ok, we've just walked through how a proof works on the simplest case imaginable.
It's precisely this simplicity that let us look into the details.

### Conjunction and commutativity

Ok, our next function is `𝔞𝔫𝔡`.
After `𝔫𝔬𝔱` this will be easier, again we can do it the same way, as a truth table:

Agda:

```agda
infixl 6 _𝔞𝔫𝔡_

_𝔞𝔫𝔡_ : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
𝔱𝔯𝔲𝔢  𝔞𝔫𝔡 𝔱𝔯𝔲𝔢  = 𝔱𝔯𝔲𝔢
𝔱𝔯𝔲𝔢  𝔞𝔫𝔡 𝔣𝔞𝔩𝔰𝔢 = 𝔣𝔞𝔩𝔰𝔢
𝔣𝔞𝔩𝔰𝔢 𝔞𝔫𝔡 𝔱𝔯𝔲𝔢  = 𝔣𝔞𝔩𝔰𝔢
𝔣𝔞𝔩𝔰𝔢 𝔞𝔫𝔡 𝔣𝔞𝔩𝔰𝔢 = 𝔣𝔞𝔩𝔰𝔢
```

Lean:

```lean
def 𝔞𝔫𝔡 : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
  | .𝔱𝔯𝔲𝔢,  .𝔱𝔯𝔲𝔢  => .𝔱𝔯𝔲𝔢
  | .𝔱𝔯𝔲𝔢,  .𝔣𝔞𝔩𝔰𝔢 => .𝔣𝔞𝔩𝔰𝔢
  | .𝔣𝔞𝔩𝔰𝔢, .𝔱𝔯𝔲𝔢  => .𝔣𝔞𝔩𝔰𝔢
  | .𝔣𝔞𝔩𝔰𝔢, .𝔣𝔞𝔩𝔰𝔢 => .𝔣𝔞𝔩𝔰𝔢

infixl:70 " 𝔞𝔫𝔡 " => 𝔞𝔫𝔡
```

Rocq:

```coq
Definition 𝔞𝔫𝔡 (a b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 :=
  match a, b with
  | 𝔱𝔯𝔲𝔢,  𝔱𝔯𝔲𝔢  => 𝔱𝔯𝔲𝔢
  | 𝔱𝔯𝔲𝔢,  𝔣𝔞𝔩𝔰𝔢 => 𝔣𝔞𝔩𝔰𝔢
  | 𝔣𝔞𝔩𝔰𝔢, 𝔱𝔯𝔲𝔢  => 𝔣𝔞𝔩𝔰𝔢
  | 𝔣𝔞𝔩𝔰𝔢, 𝔣𝔞𝔩𝔰𝔢 => 𝔣𝔞𝔩𝔰𝔢
  end.

Infix "𝔞𝔫𝔡" := 𝔞𝔫𝔡 (at level 40, left associativity).
```

Everything is almost the same, except that for convenience we made our `𝔞𝔫𝔡` an infix operator and gave it a precedence.
As we see, each language has its own unique syntax for this, but we won't dwell on it.

And the first theorem is commutativity, which can be proved by the same analysis of all cases:

**Theorem** For any values _a_ and _b_ of type 𝔅𝔬𝔬𝔩 the following equality holds
_a_ 𝔞𝔫𝔡 _b_ = _b_ 𝔞𝔫𝔡 _a_
▷ **Proof**
Let _a_ and _b_ be arbitrary variables of type 𝔅𝔬𝔬𝔩.
By definition, four different combinations of their values are possible.

Let's consider them all
```
a=𝔱𝔯𝔲𝔢  b=𝔱𝔯𝔲𝔢  : a 𝔞𝔫𝔡 b = 𝔱𝔯𝔲𝔢 𝔞𝔫𝔡 𝔱𝔯𝔲𝔢 = 𝔱𝔯𝔲𝔢    and b 𝔞𝔫𝔡 a = 𝔱𝔯𝔲𝔢 𝔞𝔫𝔡 𝔱𝔯𝔲𝔢 = 𝔱𝔯𝔲𝔢
a=𝔱𝔯𝔲𝔢  b=𝔣𝔞𝔩𝔰𝔢 : a 𝔞𝔫𝔡 b = 𝔱𝔯𝔲𝔢 𝔞𝔫𝔡 𝔣𝔞𝔩𝔰𝔢 = 𝔣𝔞𝔩𝔰𝔢  and b 𝔞𝔫𝔡 a = 𝔣𝔞𝔩𝔰𝔢 𝔞𝔫𝔡 𝔱𝔯𝔲𝔢 = 𝔣𝔞𝔩𝔰𝔢
a=𝔣𝔞𝔩𝔰𝔢 b=𝔱𝔯𝔲𝔢  : a 𝔞𝔫𝔡 b = 𝔣𝔞𝔩𝔰𝔢 𝔞𝔫𝔡 𝔱𝔯𝔲𝔢 = 𝔣𝔞𝔩𝔰𝔢  and b 𝔞𝔫𝔡 a = 𝔱𝔯𝔲𝔢 𝔞𝔫𝔡 𝔣𝔞𝔩𝔰𝔢 = 𝔣𝔞𝔩𝔰𝔢
a=𝔣𝔞𝔩𝔰𝔢 b=𝔣𝔞𝔩𝔰𝔢 : a 𝔞𝔫𝔡 b = 𝔣𝔞𝔩𝔰𝔢 𝔞𝔫𝔡 𝔣𝔞𝔩𝔰𝔢 = 𝔣𝔞𝔩𝔰𝔢 and b 𝔞𝔫𝔡 a = 𝔣𝔞𝔩𝔰𝔢 𝔞𝔫𝔡 𝔣𝔞𝔩𝔰𝔢 = 𝔣𝔞𝔩𝔰𝔢
```

All cases are covered.
In dependently typed programming languages this carries over word for word:

Agda:
```agda
𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 : (a b : 𝔅𝔬𝔬𝔩) → a 𝔞𝔫𝔡 b ≡ b 𝔞𝔫𝔡 a
𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 𝔱𝔯𝔲𝔢  𝔱𝔯𝔲𝔢  = 𝔯𝔢𝔣𝔩
𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 𝔱𝔯𝔲𝔢  𝔣𝔞𝔩𝔰𝔢 = 𝔯𝔢𝔣𝔩
𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 𝔣𝔞𝔩𝔰𝔢 𝔱𝔯𝔲𝔢  = 𝔯𝔢𝔣𝔩
𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 𝔣𝔞𝔩𝔰𝔢 𝔣𝔞𝔩𝔰𝔢 = 𝔯𝔢𝔣𝔩
```

Lean, here we'll pick the tactic version:
```lean
theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪 : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a := by
  intro a b
  cases a
  · cases b
    · rfl
    · rfl
  · cases b
    · rfl
    · rfl
```

And Rocq:

```coq
Theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪 (a b : 𝔅𝔬𝔬𝔩) : a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a.
Proof.
  destruct a.
  + destruct b.
    - reflexivity.
    - reflexivity.
  + destruct b.
    - reflexivity.
    - reflexivity.
Qed.
```

As we see, the proofs come out a bit repetitive.
The advantage of tactics is that they let us simplify them somewhat.
Since both branches after `cases`/`destruct` have the same proof, which is easy enough to anticipate,
we can write it as:

Lean:

```lean
theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪' : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a := by
  intro a b
  cases a
  · cases b <;> rfl
  · cases b <;> rfl
```

Rocq:

```coq
Theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪' (a b : 𝔅𝔬𝔬𝔩) : a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a.
Proof.
  destruct a.
  + destruct b; reflexivity.
  + destruct b; reflexivity.
Qed.
```

Here `<;>` or `;` means: apply reflexivity in each branch, after which the branch closes right away.
And nobody stops you from combining several semicolons, so you can even do this:

Lean:

```lean
theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪'' : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a := by
  intro a b
  cases a <;> cases b <;> rfl
```

Rocq:

```coq
Theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪'' (a b : 𝔅𝔬𝔬𝔩) : a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a.
Proof.
  destruct a; destruct b; reflexivity.
Qed.
```

This is the big advantage of tactics as a metalanguage for proofs.

### Disjunction and rewrite

Now on to `𝔬𝔯`.
Yes, there's no big problem defining it with tables, for example:

Agda:
```agda
infixl 5 _𝔬𝔯ₜ_

_𝔬𝔯ₜ_ : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
𝔱𝔯𝔲𝔢  𝔬𝔯ₜ 𝔱𝔯𝔲𝔢  = 𝔱𝔯𝔲𝔢
𝔱𝔯𝔲𝔢  𝔬𝔯ₜ 𝔣𝔞𝔩𝔰𝔢 = 𝔱𝔯𝔲𝔢
𝔣𝔞𝔩𝔰𝔢 𝔬𝔯ₜ 𝔱𝔯𝔲𝔢  = 𝔱𝔯𝔲𝔢
𝔣𝔞𝔩𝔰𝔢 𝔬𝔯ₜ 𝔣𝔞𝔩𝔰𝔢 = 𝔣𝔞𝔩𝔰𝔢
```

Lean:

```lean
def 𝔬𝔯ₜ : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
  | .𝔱𝔯𝔲𝔢,  .𝔱𝔯𝔲𝔢  => .𝔱𝔯𝔲𝔢
  | .𝔱𝔯𝔲𝔢,  .𝔣𝔞𝔩𝔰𝔢 => .𝔱𝔯𝔲𝔢
  | .𝔣𝔞𝔩𝔰𝔢, .𝔱𝔯𝔲𝔢  => .𝔱𝔯𝔲𝔢
  | .𝔣𝔞𝔩𝔰𝔢, .𝔣𝔞𝔩𝔰𝔢 => .𝔣𝔞𝔩𝔰𝔢

infixl:65 " 𝔬𝔯ₜ " => 𝔬𝔯ₜ
```

Rocq:
```coq
Definition 𝔬𝔯ₜ (a b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 :=
  match a, b with
  | 𝔱𝔯𝔲𝔢,  𝔱𝔯𝔲𝔢  => 𝔱𝔯𝔲𝔢
  | 𝔱𝔯𝔲𝔢,  𝔣𝔞𝔩𝔰𝔢 => 𝔱𝔯𝔲𝔢
  | 𝔣𝔞𝔩𝔰𝔢, 𝔱𝔯𝔲𝔢  => 𝔱𝔯𝔲𝔢
  | 𝔣𝔞𝔩𝔰𝔢, 𝔣𝔞𝔩𝔰𝔢 => 𝔣𝔞𝔩𝔰𝔢
  end.

Infix "𝔬𝔯ₜ" := 𝔬𝔯ₜ (at level 50, left associativity).
```

And then proceed with case analysis again, but... let's try a slightly different path.
Case analysis is a fine method as long as there are few cases.
But already for natural numbers there are infinitely many, so we need to come up with something else.
So let's recall that `𝔬𝔯` can be defined in terms of `𝔫𝔬𝔱` and `𝔞𝔫𝔡`:

**Definition**
```
  a 𝔬𝔯 b = 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b)
```

Let's write it down:

Agda:
```agda
infixl 5 _𝔬𝔯_

_𝔬𝔯_ : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
a 𝔬𝔯 b = 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b)
```

Lean:
```lean
def 𝔬𝔯 (a b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 := 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b)

infixl:65 " 𝔬𝔯 " => 𝔬𝔯
```

Rocq:
```coq
Definition 𝔬𝔯 (a b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 := 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b).

Infix "𝔬𝔯" := 𝔬𝔯 (at level 50, left associativity).
```

Now let's prove commutativity of the `𝔬𝔯` operation.
Of course, nobody stops us from doing case analysis as before.
But the new definition opens up a new path for us:

**Theorem** For any values _a_ and _b_ of type 𝔅𝔬𝔬𝔩 the following equality holds
_a_ 𝔬𝔯 _b_ = _b_ 𝔬𝔯 _a_
▷ **Proof**
The equality is proved by the following chain of equalities:
```
a 𝔬𝔯 b =
= 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b) =    (1) unfold the definition of 𝔬𝔯
= 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a) =    (2) commutativity of 𝔞𝔫𝔡
= b 𝔬𝔯 a                     (3) fold the definition of 𝔬𝔯 with a=b and b=a
```
◂

A few explanations for each step.
(1) is just our definition
(2) Here we used the theorem about commutativity of 𝔞𝔫𝔡.
If we rename the variables, the theorem states that _c_ 𝔞𝔫𝔡 _d_ = _d_ 𝔞𝔫𝔡 _c_
Let's apply it to the case where _c_ = 𝔫𝔬𝔱 _a_ and _d_ = 𝔫𝔬𝔱 _b_
Then
𝔫𝔬𝔱 _a_ 𝔞𝔫𝔡 𝔫𝔬𝔱 _b_ = _c_ 𝔞𝔫𝔡 _d_ = _d_ 𝔞𝔫𝔡 _c_ = 𝔫𝔬𝔱 _b_ 𝔞𝔫𝔡 𝔫𝔬𝔱 _a_
Thus 𝔫𝔬𝔱 (𝔫𝔬𝔱 _a_ 𝔞𝔫𝔡 𝔫𝔬𝔱 _b_) in the middle of the expression turned into 𝔫𝔬𝔱 (𝔫𝔬𝔱 _b_ 𝔞𝔫𝔡 𝔫𝔬𝔱 _a_)
(3) And here we fold our definition of `𝔬𝔯` back, with _a_ and _b_ swapped.

Ok, now let's try to prove it in Agda.
First, let's show what we'll end up with:

```agda
𝔬𝔯-𝔠𝔬𝔪𝔪′ : (a b : 𝔅𝔬𝔬𝔩) → a 𝔬𝔯 b ≡ b 𝔬𝔯 a
𝔬𝔯-𝔠𝔬𝔪𝔪′ a b = 𝔤𝔬
  where
    𝔞𝔲𝔵 : (w : 𝔅𝔬𝔬𝔩) → w ≡ 𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a → 𝔫𝔬𝔱 w ≡ 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
    𝔞𝔲𝔵 _ 𝔯𝔢𝔣𝔩 = 𝔯𝔢𝔣𝔩

    𝔤𝔬 : 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b) ≡ 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
    𝔤𝔬 = 𝔞𝔲𝔵 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b) (𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 (𝔫𝔬𝔱 a) (𝔫𝔬𝔱 b))
```

Great, it compiles, the theorem is proved.
But how do you guess what to write?
How can you construct this?

The answer to this question is simple: it can't be done efficiently without an IDE or a REPL.
Personally, I use `nvim` and the `cornelis` plugin.
There are plugins for `emacs` and for VS Code.

The idea of searching for proofs in Agda is that we leave holes in the proof.
Then we peek into these holes and see lots of interesting things,
which lets us write a bit of code around them, possibly with a new hole.

Our first attempt is
```agda
𝔬𝔯-𝔠𝔬𝔪𝔪′ : (a b : 𝔅𝔬𝔬𝔩) → a 𝔬𝔯 b ≡ b 𝔬𝔯 a
𝔬𝔯-𝔠𝔬𝔪𝔪′ a b = ?
```

The whole proof is one big hole.
And when we put the cursor there, we'll see:

```
Visible Goals:
?0 : a 𝔬𝔯 b ≡ b 𝔬𝔯 a
```

Not very useful, but if we press the magic shortcut for normalizing the expression,
which means unfolding and evaluating definitions, we get:

```
————————————————————————————————————————————————————————————
Goal: 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b) ≡ 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
————————————————————————————————————————————————————————————
a b : 𝔅𝔬𝔬𝔩
```

This is exactly the goal we wrote down as the type of `𝔤𝔬`, by simple copy-paste.
Inside the `𝔫𝔬𝔱` are exactly the expressions whose equality `𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 (𝔫𝔬𝔱 a) (𝔫𝔬𝔱 b)` gives us.
All that's left is to add `𝔫𝔬𝔱` on both sides of the equality.
For that we need the helper function `𝔞𝔲𝔵`.
What's in it?
The function `𝔞𝔲𝔵` takes an argument `w` and a proof that it equals `𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a`,
and proves that then `𝔫𝔬𝔱 w` equals `𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)` as well.
That is, it puts `𝔫𝔬𝔱` on the left and on the right of an equality we already have.
Very obvious, but...
as often happens in formalization, the proof of an obvious statement isn't all that obvious.
Ok, what does the compiler see?
In pattern matching, in place of the argument of type `w ≡ 𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a` it sees `𝔯𝔢𝔣𝔩`.
It goes into the constructor `𝔯𝔢𝔣𝔩` and learns that `w` is `𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a`.
And as soon as it learns this, it happily replaces every `w`.

Indeed, let's peek into the holes.
```agda
    𝔞𝔲𝔵 : (w : 𝔅𝔬𝔬𝔩) → w ≡ 𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a → 𝔫𝔬𝔱 w ≡ 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
    𝔞𝔲𝔵 _ _ = ?
```

Here we'll see

```
Visible Goals:
?0 : 𝔫𝔬𝔱 w ≡ 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
```

And if we put `𝔯𝔢𝔣𝔩` in place of the second argument,

```agda
    𝔞𝔲𝔵 _ 𝔯𝔢𝔣𝔩 = ?
```

then... the goal changed to

```
Visible Goals:
?0 : 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a) ≡ 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
```

The compiler saw that `w ≡ 𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a`,
and happily ran off to replace everything it could.
And then `𝔯𝔢𝔣𝔩`.

All that's left is to call `𝔞𝔲𝔵` in `𝔤𝔬`.
Complicated?
Yes, plus you get the feeling that if for every function _f_ we have to prove _f_(_x_) ≡ _f_(_y_) from _x_ ≡ _y_,
we won't get far.
But Agda can build such functions on its own, using the special `rewrite` syntax:

```agda
𝔬𝔯-𝔠𝔬𝔪𝔪 : (a b : 𝔅𝔬𝔬𝔩) → a 𝔬𝔯 b ≡ b 𝔬𝔯 a
𝔬𝔯-𝔠𝔬𝔪𝔪 a b = 𝔤𝔬
  where
    𝔤𝔬 : 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b) ≡ 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
    𝔤𝔬 rewrite 𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 (𝔫𝔬𝔱 a) (𝔫𝔬𝔱 b) = 𝔯𝔢𝔣𝔩
```

What does `rewrite 𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 (𝔫𝔬𝔱 a) (𝔫𝔬𝔱 b)` do?
It creates a helper function and jumps straight into it.
From the outside it looks as if the expected type has changed.
Recall
```agda
𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 : (a b : 𝔅𝔬𝔬𝔩) → a 𝔞𝔫𝔡 b ≡ b 𝔞𝔫𝔡 a
```

We get

```agda
𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b ≡ 𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a
```

And now, thanks to our compiler pragma `BUILTIN EQUALITY`, the compiler will find the left-hand expression in the goal
and replace it with the right-hand one, effectively doing the equivalent of `𝔞𝔲𝔵` for us.
What will we end up with?
I don't know, we need a hole to peek into

```agda
    𝔤𝔬 rewrite 𝔞𝔫𝔡-𝔠𝔬𝔪𝔪 (𝔫𝔬𝔱 a) (𝔫𝔬𝔱 b) = ?
```

In the hole we see
```
𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a) ≡ 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
```

The left and right sides of ≡ are the same expression, and that's `𝔯𝔢𝔣𝔩`!
And that's how we got our proof.

![How rewrite works](rewrite.en.png)

Okay, let's compare how this is done with tactics in Lean.
First we write the statement:

```lean
theorem 𝔬𝔯_𝔠𝔬𝔪𝔪 : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔬𝔯 b = b 𝔬𝔯 a := by
```

We look at the proof state

```
⊢ ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔬𝔯 b = b 𝔬𝔯 a
```

By analogy with the previous proof `𝔞𝔫𝔡_𝔠𝔬𝔪𝔪`, we want to move the variables under the quantifier into the context:

```
  intro a b
```

the state becomes

```
a b : 𝔅𝔬𝔬𝔩
⊢ a 𝔬𝔯 b = b 𝔬𝔯 a
```

Now we need to unfold the definition of `𝔬𝔯`.
There's a special tactic for that, we just write

```
  unfold «𝔬𝔯»
```

and Lean will substitute the definition of the function `𝔬𝔯` into the goal:

```
a b : 𝔅𝔬𝔬𝔩
⊢ 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b) = 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
```

A small detail: we need the «» quotes to show that `𝔬𝔯` is an infix operator,
for an ordinary function they aren't needed.

Ok, now we need to apply `𝔞𝔫𝔡_𝔠𝔬𝔪𝔪`.
Let's do it!

```
  rw [𝔞𝔫𝔡_𝔠𝔬𝔪𝔪]
```

We see that `rewrite` got shortened to `rw`, and we also don't have to guess the arguments.
This tactic will find on its own, by pattern, with which arguments the theorem can be substituted.
And even more, it will notice reflexivity after this step and mark the proof as complete.

```
Goals accomplished 🎉
```

We see that tactics take a lot of routine off our hands.
The complete proof:

```lean
theorem 𝔬𝔯_𝔠𝔬𝔪𝔪 : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔬𝔯 b = b 𝔬𝔯 a := by
  intro a b
  unfold «𝔬𝔯»
  rw [𝔞𝔫𝔡_𝔠𝔬𝔪𝔪]
```

The proof in Rocq is completely analogous to Lean.

```coq
Theorem 𝔬𝔯_𝔠𝔬𝔪𝔪 (a b : 𝔅𝔬𝔬𝔩) : a 𝔬𝔯 b = b 𝔬𝔯 a.
Proof.
  unfold "𝔬𝔯".
  rewrite 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪.
  reflexivity.
Qed.
```

Only we don't need `intro`, because we chose the notation without a quantifier,
in which case the arguments land in the context automatically, so at the start we already have

```
1 subgoal
a, b : 𝔅𝔬𝔬𝔩
========================= (1 / 1)
a 𝔬𝔯 b = b 𝔬𝔯 a
```

Next, after `unfold`:

```
1 subgoal
a, b : 𝔅𝔬𝔬𝔩
========================= (1 / 1)
𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b) = 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
```

`rewrite` will also find on its own, just from the hint `𝔞𝔫𝔡_𝔠𝔬𝔪𝔪`, what needs to be replaced:

```
1 subgoal
a, b : 𝔅𝔬𝔬𝔩
========================= (1 / 1)
𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a) = 𝔫𝔬𝔱 (𝔫𝔬𝔱 b 𝔞𝔫𝔡 𝔫𝔬𝔱 a)
```

Except it won't realize right away that we've got reflexivity,
we have to explain it with a final `reflexivity` command to get

```
0 subgoals
All goals completed.
```

Let's recall now that we have two identical functions, `𝔬𝔯ₜ` and `𝔬𝔯`.
But this hasn't been proved yet.

**Theorem**. 𝔬𝔯ₜ and 𝔬𝔯 are one and the same function, that is,
for any _a_ and _b_ of type 𝔅𝔬𝔬𝔩 we have
_a_ 𝔬𝔯ₜ _b_ = _a_ 𝔬𝔯 _b_
▷ **Proof**
By case analysis
◂

These proofs are easy to do in our programming languages:

Agda:
```agda
𝔬𝔯ₜ-𝔬𝔯 : (a b : 𝔅𝔬𝔬𝔩) → a 𝔬𝔯ₜ b ≡ a 𝔬𝔯 b
𝔬𝔯ₜ-𝔬𝔯 𝔱𝔯𝔲𝔢  𝔱𝔯𝔲𝔢  = 𝔯𝔢𝔣𝔩
𝔬𝔯ₜ-𝔬𝔯 𝔱𝔯𝔲𝔢  𝔣𝔞𝔩𝔰𝔢 = 𝔯𝔢𝔣𝔩
𝔬𝔯ₜ-𝔬𝔯 𝔣𝔞𝔩𝔰𝔢 𝔱𝔯𝔲𝔢  = 𝔯𝔢𝔣𝔩
𝔬𝔯ₜ-𝔬𝔯 𝔣𝔞𝔩𝔰𝔢 𝔣𝔞𝔩𝔰𝔢 = 𝔯𝔢𝔣𝔩
```

Lean:
```lean
theorem 𝔬𝔯ₜ_𝔬𝔯 : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔬𝔯ₜ b = a 𝔬𝔯 b := by
  intro a b
  cases a <;> cases b <;> rfl
```

Rocq:
```coq
Theorem 𝔬𝔯ₜ_𝔬𝔯 (a b : 𝔅𝔬𝔬𝔩) : a 𝔬𝔯ₜ b = a 𝔬𝔯 b.
Proof.
  destruct a; destruct b; reflexivity.
Qed.
```

Here we see that in mathematics functions
that take equal values on equal arguments
are usually considered equal.
In mathematics, after that we can quite easily replace `𝔬𝔯ₜ` with `𝔬𝔯` and vice versa.
For example, we can conclude that `𝔬𝔯ₜ` is commutative too.
But in dependent types this runs into certain difficulties.

Yes, we can prove `𝔬𝔯ₜ-𝔠𝔬𝔪𝔪`.
Moreover, we can prove it via `𝔬𝔯-𝔠𝔬𝔪𝔪` without case analysis.
That is, `𝔬𝔯ₜ-𝔠𝔬𝔪𝔪` will follow from `𝔬𝔯-𝔠𝔬𝔪𝔪`.
But we can't prove a theorem that would state this in the general case.
We're also limited in proving various statements when a function takes a function.
That is, we've seemingly proved that two functions are equal.
But we can't use that directly, each case needs separate proof code.
This is a problem common to all proof assistants, and in its general form it got the name setoid hell.

But there is a way out!
If a statement can't be proved, we simply add a new axiom!
In Lean it's already there (`funext`), and it's actually not an axiom but a theorem derived from `Quot.sound`, whereas in Agda and Rocq it has to be declared separately.

We've just stepped on one of the classic landmines of formalization.
What's "obvious" on paper often leads to boilerplate in proofs.
There aren't many such landmines, but they're well known:
function equality, transport in dependent types, conversions between numeric types.
And sooner or later everyone who formalizes something more serious than `𝔅𝔬𝔬𝔩` runs into them.
Before LLMs came along and took over part of this work with great pleasure, and even more,
this slowed formalization down a lot and required dedicated specialists.

## Natural numbers

The type `𝔅𝔬𝔬𝔩` has only two elements.
Now let's consider a type with infinitely many elements.
Of course, it's the natural numbers.
Here the Peano axioms will come in handy, named after the Italian mathematician who loved formalizing everything in sight and even invented his own artificial language for it,
and who showed that all of arithmetic can be built from zero and the "next number" operation.
Dedekind did it earlier, but his name stuck more to the real numbers.
They will let us move forward a bit and see what recursion is,
and how more practical things are implemented.
It's a classic, good, basic example.
God made the integers, all else is the work of man
© Kronecker

**Definition**
Natural numbers are the objects built by the following rules:
* Zero is a natural number.
* If _n_ is natural, then _n_' is natural too.
* Apart from those listed above, there are no other natural numbers.

This definition maps perfectly onto algebraic data types,
which lie at the core of dependently typed programming languages.
This definition can be translated one-to-one with the following syntax:

Agda:
```agda
data 𝔑𝔞𝔱 : Set where
  𝔷𝔢𝔯𝔬 : 𝔑𝔞𝔱
  𝔰𝔲𝔠  : 𝔑𝔞𝔱 → 𝔑𝔞𝔱
```

Lean:
```lean
inductive 𝔑𝔞𝔱 where
  | 𝔷𝔢𝔯𝔬
  | 𝔰𝔲𝔠 (n : 𝔑𝔞𝔱)
```

Rocq:
```coq
Inductive 𝔑𝔞𝔱 :=
  | 𝔷𝔢𝔯𝔬
  | 𝔰𝔲𝔠 (n : 𝔑𝔞𝔱).
```

Wonderful!
Except that at school I was taught that the natural numbers start from one.
But, as Hilbert said, instead of points, lines and planes one should be able to say tables, chairs and beer mugs.
In logic and computer science zero is often considered natural.

So zero in our syntax will be `𝔷𝔢𝔯𝔬`, one is `𝔷𝔢𝔯𝔬'` or `𝔰𝔲𝔠 𝔷𝔢𝔯𝔬`, two is `𝔷𝔢𝔯𝔬''` or `𝔰𝔲𝔠 (𝔰𝔲𝔠 𝔷𝔢𝔯𝔬)`.
So we can see that the constructor name `𝔰𝔲𝔠` is short for successor.
In a way this definition resembles a list of units (a type with one value).
But our programming languages seem to be perfectly tailored to such definitions.

So, we have a successor constructor.
That's enough to define addition.

**Definition**
The sum of natural numbers _m_ and _n_ is the number obtained by the following rules:
* _m_ + 0 = _m_
* _m_ + _n_' = (_m_ + _n_)'

How does it work?
It's just a verbal description of the following Python function:

```python
def add(m, n):
    if n == 0:
        return m
    else:
        return add(m, n - 1) + 1
```

It may be a bit unclear why there's `n-1` there.
It's just that in the `else` branch we need to remove the prime from a number that is guaranteed to have one, and that's subtracting one.

In our programming languages this can be written almost mathematically:

Agda:
```agda
infixl 6 _+_

_+_ : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → 𝔑𝔞𝔱
m + 𝔷𝔢𝔯𝔬  = m
m + 𝔰𝔲𝔠 n = 𝔰𝔲𝔠 (m + n)
```

Lean:
```lean
def 𝔞𝔡𝔡 : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → 𝔑𝔞𝔱
  | m, .𝔷𝔢𝔯𝔬  => m
  | m, .𝔰𝔲𝔠 n => .𝔰𝔲𝔠 (𝔞𝔡𝔡 m n)

infixl:65 " + " => 𝔞𝔡𝔡
```

Rocq:
```coq
Fixpoint 𝔞𝔡𝔡 (m n : 𝔑𝔞𝔱) : 𝔑𝔞𝔱 :=
  match n with
  | 𝔷𝔢𝔯𝔬  => m
  | 𝔰𝔲𝔠 k => 𝔰𝔲𝔠 (𝔞𝔡𝔡 m k)
  end.

Infix "+" := 𝔞𝔡𝔡.
```

Again, everything seems identical.

Here I need to say a few words about structural recursion.
It was covered in more detail in the [article on the Curry–Howard isomorphism](https://github.com/mustitz/blabber/blob/master/articles/2609-curry-howard/main.en.md).
Here I'll say just a couple of words.
There are functions, also called total, that are guaranteed to compute a result in finite time.
Remember the halting problem for Turing machines?
Well, there's no contradiction here, because such functions are not Turing-complete.
But they're powerful enough for most practical tasks.
How do we guarantee that a function will definitely exit the recursion?
Find an argument whose structure keeps shrinking.
When we run this `Fixpoint` in Rocq, we can read:

```
𝔞𝔡𝔡 is defined
𝔞𝔡𝔡 is recursively defined (guarded on 2nd argument)
```

That is, the compiler found that the second argument was `𝔰𝔲𝔠 k`, and in the recursive call it got stripped down to just `k`.
Its structure got simpler.
And since you can't keep simplifying forever, at some point it has to end.

All proof functions must be total.
In Rocq, `Fixpoint` emphasizes that the function is recursive and total.

Now it's time for proofs.
Our goal is commutativity.
First, we'll warm up a bit and try to prove the following

**Lemma** For any natural number _m_ the following equality holds
_m_ + 0 = _m_
▷ **Proof**
Just substitute _m_ and 0 into the definition of addition, we get the first case,
which immediately gives us _m_ + 0 = _m_
◂

A simple computation, closed by `𝔯𝔢𝔣𝔩`:

Agda:
```agda
𝔞𝔡𝔡-𝔷𝔢𝔯𝔬 : (m : 𝔑𝔞𝔱) → m + 𝔷𝔢𝔯𝔬 ≡ m
𝔞𝔡𝔡-𝔷𝔢𝔯𝔬 m = 𝔯𝔢𝔣𝔩
```

Indeed, if we replace `𝔯𝔢𝔣𝔩` with a hole, we'll see
```
Visible Goals:
?0 : m + 𝔷𝔢𝔯𝔬 ≡ m
```

And `m + 𝔷𝔢𝔯𝔬` is the first clause of the pattern matching, which can be evaluated completely without a recursive call.
You can make sure of this by normalizing, we'll see
```
Goal: m ≡ m
————————————————————————————————————————————————————————————
m : 𝔑𝔞𝔱
```
That's why `𝔯𝔢𝔣𝔩` works.

In the other languages it's analogous, via tactics:

Lean:
```lean
theorem 𝔞𝔡𝔡_𝔷𝔢𝔯𝔬 : ∀ (m : 𝔑𝔞𝔱), m + 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 = m := by
  intro m
  rfl
```

Rocq:
```coq
Lemma 𝔞𝔡𝔡_𝔷𝔢𝔯𝔬 (m : 𝔑𝔞𝔱) : m + 𝔷𝔢𝔯𝔬 = m.
Proof.
  reflexivity.
Qed.
```

Moving on to the second theorem, here things get more interesting.
`𝔯𝔢𝔣𝔩` no longer works, because now it's the second summand that's unknown,
so the compiler can't pick any pattern-matching rule.
All that's left is a very powerful mathematical technique, induction!

**Lemma** For any natural number _n_ the following equality holds
0 + _n_ = _n_
▷ **Proof**
We'll carry out the proof by mathematical induction on _n_.
First, let's check that the equality holds for the initial value _n_ = 0
Indeed, 0 + 0 = 0 by the first rule of the definition of addition, so it holds.
Now suppose the equality holds for some arbitrary _n_, that is, 0 + _n_ = _n_,
and under this assumption let's prove that it also holds for _n_', that is, 0 + _n_' = _n_'
We have
0 + _n_' =
  = (0 + _n_)' =            second rule of addition
  = _n_'                    this is our hypothesis

Thus, by the method of mathematical induction, the equality holds for all _n_.
◂

How does it work?
Suppose we need to make sure that 0 + 5 = 5.
We've checked 0 + 0 = 0.
Then our induction step 0 + _n_ = _n_ → 0 + _n_' = _n_'
The first step: the value in place of _n_ can be increased by one: 0 + 1 = 1
The second step, again by one: 0 + 2 = 2
And so in three more steps we get to 0 + 5 = 5.

And what about formal proofs?
Induction, for which Peano added a separate axiom, is actually a part of the programming language
called recursion!
Structural recursion, to be precise.
It works sort of the other way around.
We need to prove that 0 + 5 = 5.
We make a recursive call and get 0 + 4 = 4.
We call recursively again and again, until we get 0 + 0 = 0.
Which we check.
For the pedants, I'll note that we never actually call a proof,
it's more of an imaginary construction of how it could have been executed.

![Induction and recursion](induction.en.png)

This is where we understand why structural recursion specifically is so important: it guarantees that this process ends sooner or later.
Without it, any infinite recursion would be a valid proof.
Nonsense.
But let's look in detail at what it looks like,
here `rewrite`, which we saw in `𝔬𝔯-𝔠𝔬𝔪𝔪`, will help us again:

```agda
𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 : (n : 𝔑𝔞𝔱) → 𝔷𝔢𝔯𝔬 + n ≡ n
𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 𝔷𝔢𝔯𝔬    = 𝔯𝔢𝔣𝔩
𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 (𝔰𝔲𝔠 n) rewrite 𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 n = 𝔯𝔢𝔣𝔩
```

Ok, here the recursive call is hidden behind `rewrite`.
The `𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 𝔷𝔢𝔯𝔬` branch hasn't changed.
The recursive call case is more interesting.
As always, we peek into the holes.

```
𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 (𝔰𝔲𝔠 n) = ?

Visible Goals:
?0 : 𝔷𝔢𝔯𝔬 + 𝔰𝔲𝔠 n ≡ 𝔰𝔲𝔠 n
```

after normalization it will be

```
————————————————————————————————————————————————————————————
Goal: 𝔰𝔲𝔠 (𝔷𝔢𝔯𝔬 + n) ≡ 𝔰𝔲𝔠 n
————————————————————————————————————————————————————————————
n : 𝔑𝔞𝔱
————————————————————————————————————————————————————————————
```

We've seen this before.

And then... `rewrite 𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 n`
What's that?
`𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 n` is `𝔷𝔢𝔯𝔬 + n ≡ n`
`𝔷𝔢𝔯𝔬 + n` is present in the goal, and if we just replace it, we get
`𝔰𝔲𝔠 n ≡ 𝔰𝔲𝔠 n`
Agda did the equivalent of `𝔞𝔲𝔵` for us, just as in `𝔬𝔯-𝔠𝔬𝔪𝔪`

You can make sure we didn't make a mistake by peeking into the next hole:
```
𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 (𝔰𝔲𝔠 n) rewrite 𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 n = ?

Visible Goals:
?0 : 𝔰𝔲𝔠 n ≡ 𝔰𝔲𝔠 n
```

On to tactics.
They take most of the magic upon themselves, so the proof becomes more intuitive:

Lean:
```lean
theorem 𝔷𝔢𝔯𝔬_𝔞𝔡𝔡 : ∀ (n : 𝔑𝔞𝔱), 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + n = n := by
  intro n
  induction n with
  | 𝔷𝔢𝔯𝔬 => rfl
  | 𝔰𝔲𝔠 nₚ ih =>
      simp only [𝔞𝔡𝔡]
      simp only [ih]

```

We've already seen `intro`, after it we get this state:
```
n : 𝔑𝔞𝔱
⊢ 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + n = n
```


And here we apply the induction tactic, where we specify which variable we do induction on.
Lean automatically looked at the definition of `𝔑𝔞𝔱` and made two branches, one where `n` is `𝔷𝔢𝔯𝔬`,
which is computed directly.
The other where `n` is `𝔰𝔲𝔠 nₚ`.
That's the recursive call, so an induction hypothesis gets added (`ih`).
Let's look at the state to understand it better

```
case 𝔰𝔲𝔠
nₚ : 𝔑𝔞𝔱
ih : 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + nₚ = nₚ
⊢ 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + nₚ.𝔰𝔲𝔠 = nₚ.𝔰𝔲𝔠
```


Lean figured out on its own what the induction hypothesis should be.
And also what we need to prove.
Usually I trust Lean here, so I just look at what still needs to be proved.
But for the article I had to dig into it...

So, before induction the goal was `𝔷𝔢𝔯𝔬 + n = n`, I'll use the more familiar notation.
The `induction` tactic splits `n` into two cases from the definition of `𝔑𝔞𝔱`: `𝔷𝔢𝔯𝔬` and `𝔰𝔲𝔠 nₚ`.
The first branch, substituting `𝔷𝔢𝔯𝔬` for `n`, we've already considered.
The second branch is substituting `𝔰𝔲𝔠 nₚ` for `n`, hence the goal `𝔷𝔢𝔯𝔬 + 𝔰𝔲𝔠 nₚ = 𝔰𝔲𝔠 nₚ`.
And `ih` is the same equality, only for `nₚ`: `𝔷𝔢𝔯𝔬 + nₚ = nₚ`.
That is, we assume it for `nₚ` and prove it for the next number, just like on paper.

Ok, moving on.
We want to unfold the definition of addition and simplify.
That's what the command `simp only [𝔞𝔡𝔡]` does
Which translates as: unfold `𝔞𝔡𝔡` and simplify everything that can be simplified.
New state

```
case 𝔰𝔲𝔠
nₚ : 𝔑𝔞𝔱
ih : 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + nₚ = nₚ
⊢ (𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + nₚ).𝔰𝔲𝔠 = nₚ.𝔰𝔲𝔠
```

We see that the goal changed according to the definition of addition.
And now we can apply `ih`
For `simp only`, both the definition of `𝔞𝔡𝔡` and `ih` are just equalities
by which the left-hand side can be replaced with the right-hand side.
The only difference is that we wrote the `𝔞𝔡𝔡` rules ourselves, while `ih` was given to us by induction.
After the replacement we get
`nₚ.𝔰𝔲𝔠 = nₚ.𝔰𝔲𝔠`
and again Lean automatically finds reflexivity in the goal and closes the proof.

Now Rocq.
The proof is almost the same

```coq
Lemma 𝔷𝔢𝔯𝔬_𝔞𝔡𝔡 (n : 𝔑𝔞𝔱) : 𝔷𝔢𝔯𝔬 + n = n.
Proof.
  induction n as [| nₚ IH].
  - reflexivity.
  - simpl. rewrite IH. reflexivity.
Qed.
```

But the formatting is a bit different.
We start from the state
```
1 subgoal
n : 𝔑𝔞𝔱
========================= (1 / 1)
𝔷𝔢𝔯𝔬 + n = n
```

The `induction` tactic here works by analogy with case analysis.
Also, for each branch we specify new variable names.
The vertical bar separates the branches: before it come the names for `𝔷𝔢𝔯𝔬` (nothing is needed there, so it's empty),
after it the names for `𝔰𝔲𝔠`: `nₚ` is the previous number, and `IH` is the induction hypothesis
After executing it we get

```
2 subgoals
========================= (1 / 2)
𝔷𝔢𝔯𝔬 + 𝔷𝔢𝔯𝔬 = 𝔷𝔢𝔯𝔬
========================= (2 / 2)
𝔷𝔢𝔯𝔬 + 𝔰𝔲𝔠 nₚ = 𝔰𝔲𝔠 nₚ
```

That is, we need to prove two goals.
The minus is a bullet which, just like with `destruct`, says we're starting on the first case
Which is immediately closed by `reflexivity`, since we need to prove `𝔷𝔢𝔯𝔬 + 𝔷𝔢𝔯𝔬 = 𝔷𝔢𝔯𝔬`.
The second case has the state

```
1 subgoal
nₚ : 𝔑𝔞𝔱
IH : 𝔷𝔢𝔯𝔬 + nₚ = nₚ
========================= (1 / 1)
𝔷𝔢𝔯𝔬 + 𝔰𝔲𝔠 nₚ = 𝔰𝔲𝔠 nₚ
```

Here we trust Rocq with how it built it.
And simply try to prove what we're asked to.
`simpl` means simplify, Rocq will try to compute everything it can on its own.
We get

```
nₚ : 𝔑𝔞𝔱
IH : 𝔷𝔢𝔯𝔬 + nₚ = nₚ
========================= (1 / 1)
𝔰𝔲𝔠 (𝔷𝔢𝔯𝔬 + nₚ) = 𝔰𝔲𝔠 nₚ
```

![Green is already checked](rocq-full.png)

`rewrite` will rewrite the left-hand side of `IH` in the goal into the right-hand side.
We get

```
nₚ : 𝔑𝔞𝔱
IH : 𝔷𝔢𝔯𝔬 + nₚ = nₚ
========================= (1 / 1)
𝔰𝔲𝔠 nₚ = 𝔰𝔲𝔠 nₚ
```

Reflexivity, `Qed`, hooray!
We can move on to the next one

**Theorem** For any natural numbers _m_ and _n_ the following equality holds:
_m_' + _n_ = (_m_ + _n_)'
▷ **Proof**
We'll do induction on _n_.
When _n_ = 0, direct computation works.
If the equality holds for _n_, then for _n_' we have
```
m' + n' =
  = (m' + n)' =     second rule of addition
  = ((m + n)')' =   hypothesis
  = (m + n')'       second rule, right to left
```
Which is what we needed to prove
◂

The formal proofs are also analogous to what we've already seen

Agda:
```agda
𝔰𝔲𝔠-𝔞𝔡𝔡 : (m n : 𝔑𝔞𝔱) → 𝔰𝔲𝔠 m + n ≡ 𝔰𝔲𝔠 (m + n)
𝔰𝔲𝔠-𝔞𝔡𝔡 m 𝔷𝔢𝔯𝔬    = 𝔯𝔢𝔣𝔩
𝔰𝔲𝔠-𝔞𝔡𝔡 m (𝔰𝔲𝔠 n) rewrite 𝔰𝔲𝔠-𝔞𝔡𝔡 m n = 𝔯𝔢𝔣𝔩
```

Lean:
```lean
theorem 𝔰𝔲𝔠_𝔞𝔡𝔡 : ∀ (m n : 𝔑𝔞𝔱), 𝔑𝔞𝔱.𝔰𝔲𝔠 m + n = 𝔑𝔞𝔱.𝔰𝔲𝔠 (m + n) := by
  intro m n
  induction n with
  | 𝔷𝔢𝔯𝔬 => rfl
  | 𝔰𝔲𝔠 nₚ ih =>
      simp only [𝔞𝔡𝔡]
      simp only [ih]
```

Rocq:
```coq
Lemma 𝔰𝔲𝔠_𝔞𝔡𝔡 (m n : 𝔑𝔞𝔱) : 𝔰𝔲𝔠 m + n = 𝔰𝔲𝔠 (m + n).
Proof.
  induction n as [| nₚ IH].
  - reflexivity.
  - simpl. rewrite IH. reflexivity.
Qed.
```

Finally, everything is ready for proving commutativity.
Overall everything is analogous, we just use more intermediate results:

**Theorem** Addition of natural numbers is commutative, that is,
for any natural numbers _m_ and _n_ the following holds
_m_ + _n_ = _n_ + _m_
▷ **Proof**
We'll do induction on _n_.
When _n_ = 0, we have 0 + _m_ = _m_, and we've already proved this as a lemma.
If the equality holds for _n_, then for _n_' we have
```
m + n' =
  = (m + n)' =     second rule of addition
  = (n + m)' =     hypothesis
  = n' + m         previous theorem, right to left
```
Which is what we needed to prove
◂

![Lemma graph](lemmas.en.png)

Ok, since this is the article's final goal, and the hardest one, let's try to prove these
the way it was done in the good old days.
Of course, nowadays you just give an LLM a prompt: prove it, and it proves it.
But back then you had to write the proof yourself, step by step.

### Agda

The formalization raises no doubts:

```agda
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 : (m n : 𝔑𝔞𝔱) → m + n ≡ n + m
```

Next we need to do induction on `n`.
This corresponds to pattern matching:

```agda
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m 𝔷𝔢𝔯𝔬    = ?
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m (𝔰𝔲𝔠 n) = ?
```

We leave holes, since we don't know yet what's going on there.
We see

```
Visible Goals:
?0 : m + 𝔷𝔢𝔯𝔬 ≡ 𝔷𝔢𝔯𝔬 + m
?1 : m + 𝔰𝔲𝔠 n ≡ 𝔰𝔲𝔠 n + m
```

Let's try to normalize the first one:

```
————————————————————————————————————————————————————————————
Goal: m ≡ 𝔷𝔢𝔯𝔬 + m
————————————————————————————————————————————————————————————
m : 𝔑𝔞𝔱
————————————————————————————————————————————————————————————
```

Great, this is the theorem `𝔷𝔢𝔯𝔬-𝔞𝔡𝔡` that we've already proved,
we just need its statement for `m`.
Let's apply it:

```agda
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 : (m n : 𝔑𝔞𝔱) → m + n ≡ n + m
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m 𝔷𝔢𝔯𝔬    rewrite 𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 m = ?
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m (𝔰𝔲𝔠 n) = ?
```

Holes:
```
Visible Goals:
?0 : m ≡ m
?1 : m + 𝔰𝔲𝔠 n ≡ 𝔰𝔲𝔠 n + m
```

great, the first one is obviously `𝔯𝔢𝔣𝔩`, case closed:
```agda
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m 𝔷𝔢𝔯𝔬    rewrite 𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 m = 𝔯𝔢𝔣𝔩
```

Moving on to the second.
First, as always, we normalize:

```
————————————————————————————————————————————————————————————
Goal: 𝔰𝔲𝔠 (m + n) ≡ 𝔰𝔲𝔠 n + m
————————————————————————————————————————————————————————————
m n : 𝔑𝔞𝔱
————————————————————————————————————————————————————————————
```

Which of the already proved theorems do we apply here?
Since there's no `𝔷𝔢𝔯𝔬`, only `𝔰𝔲𝔠-𝔞𝔡𝔡` is left.
We figure that if we take `𝔰𝔲𝔠-𝔞𝔡𝔡 n m`, we get `𝔰𝔲𝔠 n + m ≡ 𝔰𝔲𝔠 (n + m)`,
the same theorem with `n` and `m` swapped.
But that's exactly what we need!
We do a `rewrite`:

```
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m (𝔰𝔲𝔠 n) rewrite 𝔰𝔲𝔠-𝔞𝔡𝔡 n m = ?
Visible Goals:
?0 : 𝔰𝔲𝔠 (m + n) ≡ 𝔰𝔲𝔠 (n + m)
```

![The same goal in the editor](agda-full.png)

Great, now we need to replace `m + n` with `n + m`, which is the induction hypothesis/recursive call.
We need to do a second `rewrite` in a row, and the following syntax is used for that:

```
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m (𝔰𝔲𝔠 n) rewrite 𝔰𝔲𝔠-𝔞𝔡𝔡 n m | 𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m n = ?
Visible Goals:
?0 : 𝔰𝔲𝔠 (n + m) ≡ 𝔰𝔲𝔠 (n + m)
```

Oh! Left and right are one and the same, `𝔯𝔢𝔣𝔩`, the compiler is happy, the theorem is proved:

```agda
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 : (m n : 𝔑𝔞𝔱) → m + n ≡ n + m
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m 𝔷𝔢𝔯𝔬    rewrite 𝔷𝔢𝔯𝔬-𝔞𝔡𝔡 m = 𝔯𝔢𝔣𝔩
𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m (𝔰𝔲𝔠 n) rewrite 𝔰𝔲𝔠-𝔞𝔡𝔡 n m | 𝔞𝔡𝔡-𝔠𝔬𝔪𝔪 m n = 𝔯𝔢𝔣𝔩
```

### Lean

Ok, we type in the statement of the theorem, no big problem here

```lean
theorem 𝔞𝔡𝔡_𝔠𝔬𝔪𝔪 : ∀ (m n : 𝔑𝔞𝔱), m + n = n + m := by
```

We look at the proof state:

```
⊢ ∀ (m n : 𝔑𝔞𝔱), m + n = n + m
```

It starts with the ∀ quantifier, so the first idea is `intro`:

```
intro m n

m n : 𝔑𝔞𝔱
⊢ m + n = n + m
```

The state changed, now it's time to apply induction.
We already know the tactic:

```
induction n with
| 𝔷𝔢𝔯𝔬 => sorry
| 𝔰𝔲𝔠 n ih => sorry
```

Here we see that wherever proofs are expected, you can always write `sorry`.
Which means: I know there should be a proof here, but it's not a priority right now, I'll come back to it later.
The compiler will warn you with a message:

```
▼ 106:9-106:24: warning:
declaration uses `sorry`
```

A very common way of searching for a proof: write `sorry`, look at what's expected there and what the proof looks like overall,
and then gradually move forward.
If you hover the cursor over the first `sorry`, you can see

```
case 𝔷𝔢𝔯𝔬
m : 𝔑𝔞𝔱
⊢ m + 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 = 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + m
```

Ok, let's see how Lean can simplify this expression:

```
induction n with
| 𝔷𝔢𝔯𝔬 =>
    simp only [𝔞𝔡𝔡]
    sorry
| 𝔰𝔲𝔠 n ih => sorry

case 𝔷𝔢𝔯𝔬
m : 𝔑𝔞𝔱
⊢ m = 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + m
```

Indeed, it simplified a bit, and we got the ready-made lemma `𝔷𝔢𝔯𝔬_𝔞𝔡𝔡`, which we can apply:

```lean
theorem 𝔞𝔡𝔡_𝔠𝔬𝔪𝔪 : ∀ (m n : 𝔑𝔞𝔱), m + n = n + m := by
  intro m n
  induction n with
  | 𝔷𝔢𝔯𝔬 =>
      simp only [𝔞𝔡𝔡]
      simp only [𝔷𝔢𝔯𝔬_𝔞𝔡𝔡]
  | 𝔰𝔲𝔠 n ih => sorry
```

Ok, one `sorry` is closed.
Moving on to the second:

```
case 𝔰𝔲𝔠
m n : 𝔑𝔞𝔱
ih : m + n = n + m
⊢ m + n.𝔰𝔲𝔠 = n.𝔰𝔲𝔠 + m
```

Well, we know we need to apply `𝔰𝔲𝔠_𝔞𝔡𝔡`, we see the pattern, let's try:

```
| 𝔰𝔲𝔠 n ih =>
    simp only [𝔰𝔲𝔠_𝔞𝔡𝔡]
    sorry

case 𝔰𝔲𝔠
m n : 𝔑𝔞𝔱
ih : m + n = n + m
⊢ m + n.𝔰𝔲𝔠 = (n + m).𝔰𝔲𝔠
```

Now... `m + n.𝔰𝔲𝔠` is the second rule of addition, which we can also apply

```
| 𝔰𝔲𝔠 n ih =>
    simp only [𝔰𝔲𝔠_𝔞𝔡𝔡]
    simp only [𝔞𝔡𝔡]
    sorry

case 𝔰𝔲𝔠
m n : 𝔑𝔞𝔱
ih : m + n = n + m
⊢ (m + n).𝔰𝔲𝔠 = (n + m).𝔰𝔲𝔠
```

And now, looking at the state, we see that the induction hypothesis replaces exactly what's needed.
And indeed, this closes the proof!

In the end we have:

```lean
theorem 𝔞𝔡𝔡_𝔠𝔬𝔪𝔪 : ∀ (m n : 𝔑𝔞𝔱), m + n = n + m := by
  intro m n
  induction n with
  | 𝔷𝔢𝔯𝔬 =>
      simp only [𝔞𝔡𝔡]
      simp only [𝔷𝔢𝔯𝔬_𝔞𝔡𝔡]
  | 𝔰𝔲𝔠 n ih =>
      simp only [𝔰𝔲𝔠_𝔞𝔡𝔡]
      simp only [𝔞𝔡𝔡]
      simp only [ih]
```

### Rocq

Ok, let's start again with the statement, and below each step we'll show the proof state:

```coq
Theorem 𝔞𝔡𝔡_𝔠𝔬𝔪𝔪 (m n : 𝔑𝔞𝔱) : m + n = n + m.
Proof.

1 subgoal
m, n : 𝔑𝔞𝔱
========================= (1 / 1)
m + n = n + m
```

Ok, we know we need induction on `n`:

```
  induction n as [| n IH].

2 subgoals
m : 𝔑𝔞𝔱
========================= (1 / 2)
m + 𝔷𝔢𝔯𝔬 = 𝔷𝔢𝔯𝔬 + m
========================= (2 / 2)
m + 𝔰𝔲𝔠 n = 𝔰𝔲𝔠 n + m
```

We see two goals, and to enter the first one we need a bullet.
We've already used plus and minus as bullets...
Let's pick the asterisk

```
  *

1 subgoal
(1 unfocused at this level)
m : 𝔑𝔞𝔱
========================= (1 / 1)
m + 𝔷𝔢𝔯𝔬 = 𝔷𝔢𝔯𝔬 + m
```

Well... we want to simplify.
If in Agda and Lean we specified exactly what we wanted to unfold,
then in the case of Rocq things are simpler: simplify everything you can:

```
  * simpl.

1 subgoal
(1 unfocused at this level)
m : 𝔑𝔞𝔱
========================= (1 / 1)
m = 𝔷𝔢𝔯𝔬 + m
```

Simplified nicely, now all that's left is to apply our lemma about adding zero:

```
  * simpl. rewrite 𝔷𝔢𝔯𝔬_𝔞𝔡𝔡.

1 subgoal
(1 unfocused at this level)
m : 𝔑𝔞𝔱
========================= (1 / 1)
m = m
```

Ok, here it's clear that `reflexivity` will close this goal

```
  * simpl. rewrite 𝔷𝔢𝔯𝔬_𝔞𝔡𝔡. reflexivity.

0 subgoals
(1 unfocused at this level)
Next goal (use bullet '*'):
m + 𝔰𝔲𝔠 n = 𝔰𝔲𝔠 n + m
```

moving on to the next one:

```
  *
1 subgoal
m, n : 𝔑𝔞𝔱
IH : m + n = n + m
========================= (1 / 1)
m + 𝔰𝔲𝔠 n = 𝔰𝔲𝔠 n + m
```

Again, the first step is to simplify, and only then look:

```
  * simpl.
1 subgoal
m, n : 𝔑𝔞𝔱
IH : m + n = n + m
========================= (1 / 1)
𝔰𝔲𝔠 (m + n) = 𝔰𝔲𝔠 n + m
```

Ok, now, according to plan, we apply `𝔰𝔲𝔠_𝔞𝔡𝔡`:

```
  * simpl. rewrite 𝔰𝔲𝔠_𝔞𝔡𝔡.

1 subgoal
m, n : 𝔑𝔞𝔱
IH : m + n = n + m
========================= (1 / 1)
𝔰𝔲𝔠 (m + n) = 𝔰𝔲𝔠 (n + m)
```

Here we see that `IH` reduces it to an equality.
We savor the moment a bit:

```
  * simpl. rewrite 𝔰𝔲𝔠_𝔞𝔡𝔡. rewrite IH.

1 subgoal
m, n : 𝔑𝔞𝔱
IH : m + n = n + m
========================= (1 / 1)
𝔰𝔲𝔠 (n + m) = 𝔰𝔲𝔠 (n + m)
```

And we finish it off:

```coq
Theorem 𝔞𝔡𝔡_𝔠𝔬𝔪𝔪 (m n : 𝔑𝔞𝔱) : m + n = n + m.
Proof.
  induction n as [| n IH].
  * simpl. rewrite 𝔷𝔢𝔯𝔬_𝔞𝔡𝔡. reflexivity.
  * simpl. rewrite 𝔰𝔲𝔠_𝔞𝔡𝔡. rewrite IH. reflexivity.
Qed.
```

## Relations

We could have stopped here.
But I promised to explain why there's the superscript `ᵇ` in `≡ᵇ`, and promises must be kept.
Relations are a fairly important topic in mathematics, they're everywhere: equality, order, divisibility.
Without them the picture is incomplete, and in dependent types they're written so elegantly
that new tools appear both for proofs and for ordinary code.
So I couldn't pass them by.

What's the simplest relation on the set of natural numbers?
Equality doesn't count, because it's a general thing that we've already defined once for all types, and we're interested in something specifically about numbers.
The simplest are the order relations, `<`, `≤`, `>`, `≥`, and we'll consider `≤`.
So, we need to compare two natural numbers.
What will any programmer do?
Of course, write a function `𝔩𝔢𝔰𝔰_𝔢𝔮`:

Agda:

```agda
infix 4 _≤ᵇ_

_≤ᵇ_ : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → 𝔅𝔬𝔬𝔩
𝔷𝔢𝔯𝔬  ≤ᵇ _     = 𝔱𝔯𝔲𝔢
𝔰𝔲𝔠 _ ≤ᵇ 𝔷𝔢𝔯𝔬  = 𝔣𝔞𝔩𝔰𝔢
𝔰𝔲𝔠 m ≤ᵇ 𝔰𝔲𝔠 n = m ≤ᵇ n
```

Lean:

```lean
def 𝔩𝔢𝔰𝔰_𝔢𝔮 : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → 𝔅𝔬𝔬𝔩
  | .𝔷𝔢𝔯𝔬,  _      => .𝔱𝔯𝔲𝔢
  | .𝔰𝔲𝔠 _, .𝔷𝔢𝔯𝔬  => .𝔣𝔞𝔩𝔰𝔢
  | .𝔰𝔲𝔠 m, .𝔰𝔲𝔠 n => 𝔩𝔢𝔰𝔰_𝔢𝔮 m n

infix:50 " ≤ᵇ " => 𝔩𝔢𝔰𝔰_𝔢𝔮
```

Rocq:
```coq
Fixpoint 𝔩𝔢𝔰𝔰_𝔢𝔮 (m n : 𝔑𝔞𝔱) : 𝔅𝔬𝔬𝔩 :=
  match m, n with
  | 𝔷𝔢𝔯𝔬,   _      => 𝔱𝔯𝔲𝔢
  | 𝔰𝔲𝔠 _,  𝔷𝔢𝔯𝔬   => 𝔣𝔞𝔩𝔰𝔢
  | 𝔰𝔲𝔠 mₚ, 𝔰𝔲𝔠 nₚ => 𝔩𝔢𝔰𝔰_𝔢𝔮 mₚ nₚ
  end.

Infix "≤ᵇ" := 𝔩𝔢𝔰𝔰_𝔢𝔮 (at level 70).
```

I think this code is clear: zero is less than or equal to any number, a nonzero number is greater than zero,
and if there's no zero among the numbers, we decrease both by one and repeat the process.
The structural recursion here is the same as in addition, so the properties of ≤ᵇ can be proved the same way
as before, for example transitivity.

Agda:
```agda
≤ᵇ-𝔱𝔯𝔞𝔫𝔰 : (m n k : 𝔑𝔞𝔱) → (m ≤ᵇ n) ≡ 𝔱𝔯𝔲𝔢 → (n ≤ᵇ k) ≡ 𝔱𝔯𝔲𝔢 → (m ≤ᵇ k) ≡ 𝔱𝔯𝔲𝔢
≤ᵇ-𝔱𝔯𝔞𝔫𝔰 𝔷𝔢𝔯𝔬    _       _       _  _  = 𝔯𝔢𝔣𝔩
≤ᵇ-𝔱𝔯𝔞𝔫𝔰 (𝔰𝔲𝔠 m) 𝔷𝔢𝔯𝔬    _       () _
≤ᵇ-𝔱𝔯𝔞𝔫𝔰 (𝔰𝔲𝔠 m) (𝔰𝔲𝔠 n) 𝔷𝔢𝔯𝔬    _  ()
≤ᵇ-𝔱𝔯𝔞𝔫𝔰 (𝔰𝔲𝔠 m) (𝔰𝔲𝔠 n) (𝔰𝔲𝔠 k) p  q  = ≤ᵇ-𝔱𝔯𝔞𝔫𝔰 m n k p q
```

Lean:
```lean
theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔱𝔯𝔞𝔫𝔰 : ∀ (m n k : 𝔑𝔞𝔱),
    (m ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 → (n ≤ᵇ k) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 → (m ≤ᵇ k) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 := by
  intro m
  induction m with
  | 𝔷𝔢𝔯𝔬 =>
      intro n k h₁ h₂
      rfl
  | 𝔰𝔲𝔠 m ih =>
      intro n k h₁ h₂
      cases n
      · simp only [𝔩𝔢𝔰𝔰_𝔢𝔮] at h₁
        contradiction
      · cases k
        · simp only [𝔩𝔢𝔰𝔰_𝔢𝔮] at h₂
          contradiction
        · simp only [𝔩𝔢𝔰𝔰_𝔢𝔮] at h₁ h₂ ⊢
          exact ih _ _ h₁ h₂
```

![A false hypothesis in the context](lean-full.png)

Rocq:
```coq
Theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔱𝔯𝔞𝔫𝔰 : forall m n k : 𝔑𝔞𝔱,
  (m ≤ᵇ n) = 𝔱𝔯𝔲𝔢 -> (n ≤ᵇ k) = 𝔱𝔯𝔲𝔢 -> (m ≤ᵇ k) = 𝔱𝔯𝔲𝔢.
Proof.
  intro m.
  induction m as [| m IH].
  - intros n k h₁ h₂.
    reflexivity.
  - intros n k h₁ h₂.
    destruct n as [| n].
    + simpl in h₁.
      discriminate h₁.
    + destruct k as [| k].
      * simpl in h₂.
        discriminate h₂.
      * simpl in h₁, h₂ |- *.
        exact (IH n k h₁ h₂).
Qed.
```

I won't explain the code in detail.
That would take us very far from our goal.
Let's just assume you asked an LLM and it gave you the result.
But what's new there is a contradiction, a situation that can't possibly arise.
In Agda it's `()` in pattern matching, in Lean `contradiction`, in Rocq `discriminate` on a hypothesis from the context that contains a contradiction.
We have two such cases, and in both a nonzero number is supposedly less than or equal to zero,
cases we can never end up in, because that contradicts the definition of our comparison function.

It seems there's no other option, but... there is.
We've already run into this when we looked at `≡`.
The idea is to construct a data type that depends on two numbers.
If the inequality is false, it won't contain any value.
And if the inequality holds, it will contain evidence of why it's true.

Here's this type:

Agda:
```agda
data _≤_ : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → Set where
  𝔰𝔞𝔪𝔢 : {n : 𝔑𝔞𝔱} → n ≤ n
  𝔰𝔱𝔢𝔭 : {m n : 𝔑𝔞𝔱} → m ≤ n → m ≤ 𝔰𝔲𝔠 n

infix 4 _≤_
```

Lean:
```lean
inductive 𝔏𝔢𝔰𝔰𝔈𝔮 : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → Prop where
  | 𝔰𝔞𝔪𝔢 {n : 𝔑𝔞𝔱} : 𝔏𝔢𝔰𝔰𝔈𝔮 n n
  | 𝔰𝔱𝔢𝔭 {m n : 𝔑𝔞𝔱} : 𝔏𝔢𝔰𝔰𝔈𝔮 m n → 𝔏𝔢𝔰𝔰𝔈𝔮 m (.𝔰𝔲𝔠 n)

infix:50 " ≤ " => 𝔏𝔢𝔰𝔰𝔈𝔮
```

Rocq:
```coq
Inductive 𝔏𝔢𝔰𝔰𝔈𝔮 : 𝔑𝔞𝔱 -> 𝔑𝔞𝔱 -> Prop :=
  | 𝔰𝔞𝔪𝔢 (n : 𝔑𝔞𝔱) : 𝔏𝔢𝔰𝔰𝔈𝔮 n n
  | 𝔰𝔱𝔢𝔭 (m n : 𝔑𝔞𝔱) : 𝔏𝔢𝔰𝔰𝔈𝔮 m n -> 𝔏𝔢𝔰𝔰𝔈𝔮 m (𝔰𝔲𝔠 n).

Infix "≤" := 𝔏𝔢𝔰𝔰𝔈𝔮 (at level 70).
```

That is, proving _m_ ≤ _n_ means constructing a value of this type.
The first constructor says that any number is less than or equal to itself.
The second lets us get _m_ ≤ _n_' from _m_ ≤ _n_, that is, add a prime on the right.
So `2 ≤ 4` has the value `𝔰𝔱𝔢𝔭 (𝔰𝔱𝔢𝔭 𝔰𝔞𝔪𝔢)`: `𝔰𝔞𝔪𝔢` gives `2 ≤ 2`, the first `𝔰𝔱𝔢𝔭` raises it to `2 ≤ 3`, the second to `2 ≤ 4`.
And for `4 ≤ 2` you won't be able to construct a value, because `𝔰𝔱𝔢𝔭` only increases the right-hand side, and `𝔰𝔞𝔪𝔢` requires equality.

![The type x ≤ y](leb.en.png)

Let's illustrate how transitivity is proved with this way of defining the inequality:

Agda:
```agda
≤-𝔱𝔯𝔞𝔫𝔰 : {m n k : 𝔑𝔞𝔱} → m ≤ n → n ≤ k → m ≤ k
≤-𝔱𝔯𝔞𝔫𝔰 p 𝔰𝔞𝔪𝔢     = p
≤-𝔱𝔯𝔞𝔫𝔰 p (𝔰𝔱𝔢𝔭 q) = 𝔰𝔱𝔢𝔭 (≤-𝔱𝔯𝔞𝔫𝔰 p q)
```

Lean:
```lean
theorem 𝔩𝔢_𝔱𝔯𝔞𝔫𝔰 : ∀ {m n k : 𝔑𝔞𝔱}, m ≤ n → n ≤ k → m ≤ k := by
  intro m n k h₁ h₂
  induction h₂ with
  | 𝔰𝔞𝔪𝔢 => exact h₁
  | 𝔰𝔱𝔢𝔭 _ ih => exact 𝔏𝔢𝔰𝔰𝔈𝔮.𝔰𝔱𝔢𝔭 ih
```

Rocq:
```coq
Theorem 𝔩𝔢_𝔱𝔯𝔞𝔫𝔰 (m n k : 𝔑𝔞𝔱) : m ≤ n -> n ≤ k -> m ≤ k.
Proof.
  intros h₁ h₂.
  revert h₁.
  induction h₂ as [nₚ | nₚ kₚ hₚ IH].
  - intro h₁. exact h₁.
  - intro h₁. apply 𝔰𝔱𝔢𝔭. apply IH. exact h₁.
Qed.
```

Let's compare.
We see that the proofs got noticeably simpler: no case analysis on three numbers, no impossible branches.
That's because this notation is much more natural for mathematics: we don't compute the answer, we describe what the evidence consists of.
Moreover, writing a function that returns 𝔅𝔬𝔬𝔩 can be not just hard, but outright impossible.
For example, whether a Turing machine halts on a given input.
Everyone knows that such a function doesn't exist.
But nobody stops us from defining the type "the machine halts on this input", whose evidence is a finite trace of its execution, step by step until it halts.
Want to prove that a specific machine halts?
Present this trace, and the compiler will check every step.

But in an ideal world we'd like to combine both approaches.
The advantage of `≤ᵇ` is that it's computable.
Try proving `1000 ≤ 2000` via constructors: you'd have to write a thousand `𝔰𝔱𝔢𝔭` in a row.
Whereas `1000 ≤ᵇ 2000` the compiler will simply compute, and the equality with `𝔱𝔯𝔲𝔢` will be closed by `𝔯𝔢𝔣𝔩`.
Plus we don't have to think at all about how to build the proof, computation does all the work.
So for concrete numbers we want to get the proof by computation, and reason about general properties via the type.

How do we make it so that we can use whatever is convenient at the moment and easily jump between definitions?
Prove their equivalence!
That is, two theorems: if `m ≤ᵇ n` equals `𝔱𝔯𝔲𝔢`, then `m ≤ n`, and vice versa.
And on top of them, a third one that combines them into a single equivalence.

Agda:
```agda
record _⇔_ (A B : Set) : Set where
  field
    𝔱𝔬   : A → B
    𝔣𝔯𝔬𝔪 : B → A

≤ᵇ→≤ : (m n : 𝔑𝔞𝔱) → (m ≤ᵇ n) ≡ 𝔱𝔯𝔲𝔢 → m ≤ n
≤→≤ᵇ : {m n : 𝔑𝔞𝔱} → m ≤ n → (m ≤ᵇ n) ≡ 𝔱𝔯𝔲𝔢
≤ᵇ⇔≤ : (m n : 𝔑𝔞𝔱) → ((m ≤ᵇ n) ≡ 𝔱𝔯𝔲𝔢) ⇔ (m ≤ n)
```

since in Agda we build everything from scratch, we also need to define what equivalence is.
In the other languages it's just part of the standard library:

Lean:
```lean
theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔱𝔬_𝔩𝔢 : ∀ (m n : 𝔑𝔞𝔱), (m ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 → m ≤ n
theorem 𝔩𝔢_𝔱𝔬_𝔩𝔢𝔰𝔰_𝔢𝔮 : ∀ {m n : 𝔑𝔞𝔱}, m ≤ n → (m ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢
theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔦𝔣𝔣_𝔩𝔢 : ∀ (m n : 𝔑𝔞𝔱), (m ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 ↔ m ≤ n
```

Rocq:
```coq
Theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔱𝔬_𝔩𝔢 (m n : 𝔑𝔞𝔱) : (m ≤ᵇ n) = 𝔱𝔯𝔲𝔢 -> m ≤ n.
Theorem 𝔩𝔢_𝔱𝔬_𝔩𝔢𝔰𝔰_𝔢𝔮 (m n : 𝔑𝔞𝔱) : m ≤ n -> (m ≤ᵇ n) = 𝔱𝔯𝔲𝔢.
Theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔦𝔣𝔣_𝔩𝔢 (m n : 𝔑𝔞𝔱) : (m ≤ᵇ n) = 𝔱𝔯𝔲𝔢 <-> m ≤ n.
```

Unfortunately, these proofs are rather bulky.
The curious can find them in the [repository](https://github.com/mustitz/blabber/tree/master/articles/2612-math-in-dep-types/code).
I don't want to scare off the rest.

## Wrapping up

And so, step by step, you can prove a large part of modern mathematics, Fermat's Last Theorem, the Poincaré conjecture, the Riemann Hypothesis...
Of course, I haven't covered many of the difficulties that lie in wait for mathematicians.
This is only the beginning, but I think it roughly shows how it's done.

There's a lot of discussion right now about the proof of the Riemann Hypothesis.
Ok, let's try to make sense of it with what we already know.
First, in this article we used Lean with all its tactics.
But there's what's called `core Lean`, which is even more hardcore than Agda.
There are no tactics, no pattern matching, not even recursion, only bare terms, recursors and three axioms.
The output of Lean is precisely a sequence of `core Lean` terms.
For the Riemann Hypothesis, the first unabridged version of the proof came to 61,570,595,788 bytes of `core Lean` source.
Which was checked by different kernels.

Why different kernels?
Well... any bug in a kernel could allow proving a false statement.
When many different kernels are written from scratch, the probability of them sharing the same bug goes down.
But it's not zero.
For example, one of the vulnerabilities fixed in Lean 4.34 was also present in the `nanoda` kernel,
which is written in the super-duper godlike programming language Rust.
But even that didn't save it.

The most reliable kernel is considered to be `con-leche`.
It's a verified kernel, which even has a consistency proof, that is, a proof
that you can't prove both a statement and its negation at the same time.
Of course, it has its own nuances, the project is relatively young, plus consistency can only be proved in a stronger theory (Gödel's second incompleteness theorem),
and that's exactly what was done in Lean with extra axioms, namely set theory plus inaccessible cardinals.
The proof was written by Claude under the close supervision of Joachim Breitner, so the possibility that the LLM cheated can't be ruled out completely.
A bug could also lurk in the specification.
But it's a much higher level of trust than puny humans, who make mistakes far more often.

Comparators deserve a separate mention.
Lean itself allows cheating.
`core Lean` doesn't.
Everything's in plain sight there!
For the Riemann Hypothesis they found the term corresponding to the theorem in the well-known `mathlib` library, which many pros have reviewed.
Then they found the term in the proof.
Then they compared them.
Byte-for-byte identical!
This catches a whole bunch of cheaters who use various tricks to modify the statement and pass it off as the thing that needed proving.
I hope you'll now understand this a bit better

![Chain of trust for a proof](trust.en.png)

## Outlook

Of course, the first question will be: how promising is it to learn Lean/Rocq/Agda?
The future is uncertain, so I don't know.
On the one hand, LLMs now do proofs far more efficiently than humans.
But... mathematics is everywhere.
Proving the absence of UB and memory leaks in a program is much simpler than the Riemann Hypothesis.
All of programming can be written in a formal mathematical language.
There just wasn't much practical need for it.
But Lean and LLMs may change that.

The big question is how to correctly formalize everything there is on a project in Lean.
Then the LLM will never make mistakes.
The question is: can an LLM do this on its own, or are people still needed?
And what about formalizing engineering and other sectors of the national economy?
I don't rule out that there'll be growing demand for exactly such specialists.
But my prediction is that it'll still be mostly Lean, because of its large community,
even though I love Agda and adore Rocq.
At the very least, you need to be able to read statements.

Also, the amount of verified software is growing, so if you have ideas for verified libs or domains, they might take off.
Active work is underway.
Here a proof works like a test that can't be bypassed.
Recall Dijkstra's quip: program testing can be used to show the presence of bugs, but never to show their absence.
And now you've seen with your own eyes how to prove precisely the absence.
Personally, I dream of a programming language with built-in contracts that would be translated directly into Lean.
I'm even trying to do something about it on weekends.

If I've hooked you, I highly recommend Software Foundations,
it's Rocq, but right at the intersection of programming and mathematics.
There's also the Natural Number Game, where you build the theory of natural numbers,
like we started doing here, so you can already get some practice.
More resources: Mathematics in Lean, Theorem Proving in Lean 4, Programming Language Foundations in Agda
