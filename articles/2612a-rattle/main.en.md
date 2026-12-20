# Rattle: Anthropic's New Programming Language for AI

On December 17, 2026, a Thursday, Anthropic quietly dropped a new programming language, Rattle, into their own repo [anthropics/rattle](https://github.com/anthropics/rattle), like a hotfix.
To be fair, it's not a finished product but a research preview, as the README itself honestly states.

Why another language, when languages are a dime a dozen?

Anthropic answer that right in the README.
Since more and more code is written by AI, formally proving that code is correct is becoming critically important.
The language itself is built on Rust syntax, but with dependent types.

I'm into dependent types, I've published a number of articles about them here, and I've even tried to design a similar language myself
([DESIGN.md](https://github.com/mustitz/monda/blob/b8b33f21b5d3b1eb1bfe9675b61e885ee4cfd141/DESIGN.md)).
I was really curious to see how these ideas would be implemented by a corporation with unlimited access to human and compute resources.

![A baby with a rattle among dependent type formulas](rattle-baby.jpg)

Nobody explains the name Rattle.
A rattle is a baby toy, and to rattle means to make a racket.
I see self-irony here rather than ambition.
As if Anthropic themselves are hinting that what they've released isn't a serious tool yet,
but a noisy toy that grabs attention, while it's still too early for grown-ups to actually use it.
But maybe this is exactly where the future of IT is hiding?

The Rattle compiler is written in Rattle itself and compiles itself.
The prover that the first build goes through is written in Rust, but I'll get to it later.
GitHub's language bar doesn't show any of this, because it doesn't know the .rt (Rattle) and .antt (prover language) extensions and counts only Rust.
In reality, excluding third_party, the repo has about 3.5M lines in the prover language and roughly 1.3M each in Rattle and Rust.
Rust's syntax was taken along with all its clunkiness, while dependent types let you write full-fledged contracts like in Ada+SPARK and Eiffel.


## Community Reaction

Naturally, a stunt like this couldn't fail to catch the experts' attention.

The optimists are beaming.
Very soon a rosy future will arrive where all that's left for humans is checking specifications.
Agents will write the implementation.
And not a plain one, but a magical one, with no bugs, no UB, no deadlocks, no vulnerabilities, blazingly fast and truly elegant.
What the final code looks like will stop mattering, just as almost nobody reads optimized assembly today.
[Darius Jahandarie](https://x.com/djahandarie/status/2133969540665295320), a security architect at Mercari, wrote on X that combining Rust syntax with the theory of Cubical Agda is what every PL nerd has dreamed of for the last twenty years.
He also calls for taking Rattle to production and burning trillions of tokens rewriting the world's software in it.
In his view, that's more reliable than endlessly patching holes in C, PHP and Python, or verifying them with a separate language on the side.
[Matt Harrison](https://x.com/__mharrison__/status/2134014416467403073), a well-known Pythonista and author of a pile of Python books, sees a language of its own as an obvious step for a foundation model company, since today's languages were designed for humans, not for AI.
And some people are even writing that Rust is no longer needed.

But of course, there were skeptics too.
Someone notes that provers and specification languages are exactly the category of software you can't vibe code.
Someone points out that the Rattle compiler's guarantees are currently stated more vaguely than CompCert's (the verified C compiler).
Someone insists that code readability for humans, being able to understand it and learn from it, is the sweet spot we must not lose.
Someone says that every LLM-generated programming language they've seen falls apart as soon as you dig a layer or two deeper.

## A Bit of Theory

Let's try to figure out what this new language actually is.
Everyone has surely heard of Rust, thanks to the tireless efforts of its community.
So I'll once again try to explain what dependent types are.

Whatever language I've written in, complex behavioral invariants are often impossible to express in types.
For example, that a binary search was given a sorted array.
Or that `Commit` or `Rollback` is called exactly once, and only after the transaction has been started.
Or that an HTTP response is sent only once, and repeated `Write` calls are ruled out.
Dependent types are a powerful mechanism that lets you do exactly that.
I won't go into details, you can find more in my [earlier articles](https://github.com/mustitz/blabber/tree/master/articles).
But the key thing to understand is this: dependent types let us mathematically prove statements of arbitrary complexity about a program's behavior.
This isn't just an assert saying “we'll never get here”.
It's a mathematical proof, one the compiler understands, that we really will never get there.
Dependent types are what let us state things like “after the sort function is called, the array is sorted”.
What's more, not only state them but prove them too, which makes tests not all that important.
No matter how many tests we write, “Program testing can be used to show the presence of bugs, but never to show their absence.” © Dijkstra.
There will always be a test we didn't write.
Dependent types, on the other hand, let us check all possible inputs at once, not only the ones we thought to write a test for.
Of course, you shouldn't treat them as a silver bullet.
If the specification says something other than what you meant, the proof will flawlessly confirm the wrong thing.
There have been earlier attempts to combine dependent types with imperative programming.
ATS and F\* come to mind.
But this time someone has taken it on with resources those research projects never had, the resources of Anthropic.


## Code Examples

Enough talk, time to look at some Rattle code.
Let's start with the simplest.

```rattle
#[total]
pub fn at(&self, index: usize) -> &T
    requires { index < length self.now }
    ensures { specs.IsAt self.now index result.now }
{
    unsafe { &*self.buffer.as_ptr().add(index) }
}
```

`#[total]` means the function has no UB, never panics and always terminates, but only for arguments that satisfy the conditions in the `requires` block.
Next comes the signature of the const method `at` in the vector class `Vec`, which takes a reference to self and an index, and returns the element itself, read-only.
Then comes the most interesting part for us, the word `requires`.
It's a precondition, a requirement on the program state before the function is called.
The concept isn't new, Ada+SPARK and Eiffel have had it for ages.
For years now people have been trying to sell it to C++ too, and I've grown tired of following that saga.
The condition itself is elementary, the index must be less than the vector's length.
Only the length is written unusually, not `self.length()` but `length self.now`.
This is ML notation, a functional style where the argument just follows the function name after a space, we'll dive into the details later.
And `self.now` shows up here because contracts need to distinguish the state before the call, `self.old`, from the state after, `self.new`.
For const methods, which change nothing, the plain `self.now` is all that's left.
Then comes `ensures`, the postcondition, a statement about the state after the call.
It's a rather esoteric way of saying that the function returns whatever sits in the cell at index `index`.
In fact, any verification always means two worlds at once.
The first is home to code that runs on real hardware.
And the second... the Platonic world, where the whole subject area, the domain, is formalized as mathematical definitions and statements.
Somewhere deep in the thickets of specs lies `IsAt`, which means that at index `index` the vector `self` holds `result`.
Which is exactly what we declare in the postcondition.

![Diagram of two worlds: the physical world of Rattle and the Platonic world of AnTT, connected by requires preconditions and ensures proofs](two-worlds-scheme.en.png)

Next comes the code itself.
As we can see, it's unsafe code.
But don't believe your eyes!
Sure, in classic Rust `unsafe` shifts all responsibility for the consequences onto the developer and washes its hands of it, and every mistake becomes the very UB used to scare junior C devs.
In Rattle, however, all code is 100% formally verified,
and here `unsafe` rather means you'll have to fiddle a bit more with the proofs.
The code inside `unsafe` is really just `self.buffer + index`, written in ugly Rust-like notation.

Allow me a small digression here.
Programming in Rust has always reminded me of sex in a spacesuit.
Safe?
Absolutely!
But somehow it's just not as much fun, and you constantly have to apply all sorts of patterns that only obfuscate the code, with the sole purpose of explaining the obvious to an idiot.
Rattle, on the other hand, lets you prove that your perfect code is correct, and that's real fun.
But if someone likes uglifying their code to please a dumb borrow checker, fine, that's a path too.

Here's the classic `max`:

```rattle
#[total]
pub fn max(x: u8, y: u8) -> u8
    ensures { result ≡ specs.larger x y }
{
    if x < y { y } else { x }
}
```

There's no precondition here, you can pass any arguments you like.
And the postcondition says that the natural number corresponding to the result is the larger of the two natural numbers corresponding to the arguments.
Why natural numbers? Because that's how `specs.larger` is defined.
And inside is ordinary safe code, the equivalent of `y if x < y else x`.

From here on we'll stick to just the function signature and contract:

```rattle
pub fn push(&mut self, value: T)
    ensures { self.new ≡ self.old ++ [ value ] }
```

Here `self.new` and `self.old` finally come in handy.
The postcondition says that the new vector is the old one plus one more element `value` at the end.

```rattle
pub struct Fin<const N: usize> {
    value: usize,
    ghost bounded: { value < N },
}
```

`ghost` means this field must never appear at runtime.
It lives in that second world, the Platonic one, where `specs` live too.
And `bounded` is a type invariant, a condition that will be added to every (non-const) method of the `Fin` class.
Say we want to write an `incr` (increment) function.
Without a contract it won't work, because of overflow.
We'll need to add a precondition that the value won't go out of bounds after the increment.
Then it goes through.

```rattle
pub struct Permutation<const N: usize> {
    items: [Fin<N>; N],
    ghost distinct: {
        (i j a b : ℕ) →
        i < j → j < N →
        specs.IsAt items i a → specs.IsAt items j b →
        a ≢ b
    },
}
```

And this is a permutation type.
But not just any permutation!
A bug-free one!
Sure, we can try to create a permutation with a repeated element, or with an out-of-range one.
But the compiler will ask us to prove `distinct`.
And how do you prove something false? You can't.
So our attempt at a proof will fail, and with it the chance to create a buggy instance of `Permutation`.

Let's take a closer look at what exactly can't be proven there.
Mathematically, the condition says: for any natural `i` and `j` such that `i < j < N`, `items[i] ≠ items[j]` holds.
In other words, different positions of the array hold different elements.
Let's compare the formal statement in the code with the human one, as written in math textbooks.
We see that in the code the arguments are simply declared as natural numbers.
But in ordinary informal text such variables are marked either with the quantifier `∀` or in words, like “for any”.
What's more, even the fact that `i`, `j`, `a`, `b` are natural numbers is something the reader infers from context.
Also, the condition `i < j < N` is split in two, `i < j` and `j < N`, just like in many programming languages where chained comparisons simply aren't supported.
And finally, we see our familiar `specs.IsAt`, the same predicate we saw at the very beginning.
Here it means `items[i] = a` and `items[j] = b`.
Only now does it become clear why `specs.IsAt` is needed.
In the example above the reason was hidden, and spelling it out back then would have looked redundant and confusing.


## AnTT

I clickbaited you with the title about a new programming language.
But I lied!
Because there are actually two programming languages!

We've already seen it above.
One moment it's ordinary imperative code, the next, ML notation suddenly pops up.
Let me reveal a big secret: everything in the `requires` and `ensures` blocks is code in the AnTT programming language.

What kind of beast is this?
It's a full-fledged new programming language with dependent types.
Like Agda. Like Lean.
And even more than that, a strange hybrid of the two.

![A man with tears in his eyes reaching out to Agda](agda-cubical.jpg)

How do I love thee, Cubical Agda? Let me count the ways.
I love thee for thy paths, for univalence that actually computes, for transport along any equality.
When I was designing my own programming language, I had to decide which prover to build the proofs on.
Like any programmer, I wanted total independence, but I knew that, at least at the start, Lean was far more practical.
And so, for all my love of thy cubicality, I left thee for Lean 💔

What is cubicality, and what's it actually good for?
No, this isn't about square watermelons, although those would be much easier to pack and store.
Let's take two simple generic types:

```
Result<Option<T>, E>  ≃  Option<Result<T, E>>
// Ok(None)     ↔ None
// Ok(Some(x))  ↔ Some(Ok(x))
// Err(e)       ↔ Some(Err(e))
```

This can happen, for example, when parsing a command-line argument like `git log -n`.
It can be either not given at all (`None`), or not a number (`Err`).
We can describe this type either as `Option<Result<Int, Error>>` or as `Result<Option<Int>, Error>`.
And it seems like there's no difference, until at some point two types from different parts of the project that need to be compared don't line up, and the compiler won't let you through!

This problem is especially acute in languages with dependent types, because there you often need to prove properties of objects whose types depend on values.
In Lean these two types simply stay different.
So for every lemma proven for one type, you have to prove in a separate theorem that it also works for the other, and that's a ton of boilerplate.
In cubical type theory it's enough to write, once, two functions that convert one type into the other and back, and we get a path, that is, an equality of these types.
After that, swapping one type for the other in any lemma takes one elementary step.

Even though AnTT is a research project, they've already rewritten mathlib in it (of course they did, RIIR).
For your information, mathlib is the world's largest library of formalized mathematics.
It was built over years by thousands of mathematicians for Lean.
And while they were at it, they proved the Riemann hypothesis in AnTT.

![A portal between a server room full of code and outer space full of cubical type theory formulas](two-worlds.jpg)

But I digress.
I got so carried away with my darling Agda and her cubicality that I forgot to write about the main thing, why exactly two languages are needed.
Because we have two worlds, remember?
In the first, the physical one, we write ordinary Rattle code.
In the second, the Platonic one, we write math in AnTT.
And requires, ensures, ghost fields and invariants are the wormholes between these two worlds.
That's exactly why we saw ML notation there, AnTT syntax hides inside the contracts of Rattle code.


## Gems from the Repo

Let's take a quick tour of the interesting bits I found in the repository.

The `antt/port/seplogic` directory holds a Separation Logic library.
What kind of beast is that?

Remember the programmer's childhood bogeyman?
UB, memory leaks, dangling pointers, out-of-bounds array access.
And supposedly the only way in the whole world to avoid all this is to rewrite everything in Rust.
Well, let me share some sacred knowledge with you: that's not true.
There's Separation Logic, the holy grail that lets you mathematically prove that memory handling is correct.
No matter how wild the program gets, no matter how many doubly linked circular lists it tangles together,
no matter how many ternary heaps or pointers to pointers to pointers it has,
and even if it mutates that very list in the middle of iterating over it,
if it's correct through all of this, it can be proven.
Separation Logic is the theory that makes such proofs simpler.
But, sadly, it doesn't happen automatically, unlike the far more primitive scheme of the borrow checker.
You have to give hints.
Sure, there's Coq+VST, there's VeriFast, there's CN.
But first, these are external tools that you have to keep in sync all the time.
Second, avoiding boilerplate doesn't really work out yet.
And figuring out where the proof got stuck is quite a quest.
For a human.

But not for an LLM!
Under the hood, Rattle runs on Separation Logic.
All the Rust-like ownership rules are just a layer on top for dumb code.
Interestingly, this Separation Logic looks like a port of Anthropic's own internal library written in Lean, which they never published anywhere.
The world already has Coq+VST, battle-tested for years, there's iris-lean, so there was ready-made stuff to just take and use.
But nope, it looks like Anthropic wrote their own separate version, and only then ported it to AnTT.
Part of the code was clearly inspired by existing work in the field, but some of it looks quite unique.
Overall, though, this is their very own, never-released library, not someone else's wrapper, as noted in [NOTICE.md](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/NOTICE.md).
Among the resource algebras there's `Auth`, the classic construction for concurrent code, where several threads see shared state, and one of them “knows the truth” while the others know only part of it.
So this Separation Logic isn't just about one thread and one pointer, it's about concurrency as such.
In Rust itself, unsafe code like this for concurrent data structures is mostly just promised via `unsafe impl Send`/`Sync`, with no proof at all, whereas here you can actually prove it.

`antt/tools/agda2antt` holds a translator from Agda to AnTT.
Agda has the wonderful `cubical` library, a huge chunk of ready-made mathematics for homotopy type theory.
So to port it, they decided to write a parser.
But Agda uses the academic De Morgan interval, with reversal, while the authors of AnTT chose the more practical Cartesian one, because that makes it easier to prove the kernel itself correct from scratch.
As a result, the whole lib couldn't be ported, and a few dozen declarations remained problematic, mostly where proofs depend directly on reversal.

Standing on its own is `x86-model`, a full formal model of the x86-64 processor, in both Lean and AnTT at once,
with the decoder, encoder, memory ordering, interrupts, even virtualization.
Every last sneeze in the AMD and Intel specifications is formalized.
The Rattle compiler backend (`compiler/backend/refinement`) proves that the generated assembly code exactly matches the behavior of this model,
every instruction does exactly what the formal specification allows,
so by design not a single compilation step goes unverified, all the way down to real x86 instructions.
But, as usual with verified systems, bugs hide where the proofs end, in the specifications and in what's taken on faith.
The classic example is CompCert: when it was hammered with the Csmith fuzzer, bugs were found only in the unverified parts, and not a single one in the verified core.
In Rattle's case, the first step, parsing and transforming the code, isn't proven yet, and bugs have already been found there.

![Pipeline: from Rattle code the compiler generates goals in AnTT, which rely on the lib and the specifications, and the AnTT kernel checks them, producing proofs](rattle-antt-pipeline.en.png)

The x86 model is tested, but of course we don't know how well a real chip matches its specification, as `THREAT_MODEL.md` honestly says.
Same story with Linux, there's a formal model of it (`x86-user`), but there's no way yet to check that the real kernel matches it.
But never mind, soon it'll be rewritten and formalized in Rattle.
And then the only truly finished piece of Rust code in Linux will become unnecessary,
namely the QR code generator for the panic screen.


## Quo Vadis?

Finally, let's try to figure out where this world is heading, and what to do about all of it.
Honestly, I don't know.
Maybe in a year nobody will even remember the name Rattle.
But I truly believe in the approach itself.
Of course, I have a big bias, because these are exactly the ideas I've been writing about in posts on various social networks.
So I wholeheartedly support the optimists' plans to rewrite all the world's software in Rattle,
after all, this isn't Rust, it's a whole different league.

But what should an ordinary developer do?
If formal verification really starts crowding out the usual way of writing code, we'll need people who can at least check a specification and look under the hood.
Perhaps very soon there will be a catastrophic shortage of such people.
The main barrier to entry here isn't syntax, it's the ability to formulate specifications, so it's worth building up at least basic logic (∀, →, ≡), which we saw in the code examples above, and the skill of checking that a formal statement says exactly what it should.
Separation Logic and dependent types aren't going anywhere, even if Rattle itself dies within a year.
So read [my articles on dependent types](https://github.com/mustitz/blabber/tree/master/articles)! 😉
