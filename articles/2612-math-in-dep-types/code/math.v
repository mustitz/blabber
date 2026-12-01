Inductive 𝔅𝔬𝔬𝔩 :=
  | 𝔱𝔯𝔲𝔢
  | 𝔣𝔞𝔩𝔰𝔢.

Definition 𝔫𝔬𝔱 (b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 :=
  match b with
  | 𝔱𝔯𝔲𝔢  => 𝔣𝔞𝔩𝔰𝔢
  | 𝔣𝔞𝔩𝔰𝔢 => 𝔱𝔯𝔲𝔢
  end.

Theorem 𝔫𝔬𝔱_𝔫𝔬𝔱 (a : 𝔅𝔬𝔬𝔩) : 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a.
Proof.
  destruct a.
  + reflexivity.
  + reflexivity.
Qed.

Theorem 𝔫𝔬𝔱_𝔫𝔬𝔱' : forall a : 𝔅𝔬𝔬𝔩, 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a.
Proof.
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

Definition 𝔞𝔫𝔡 (a b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 :=
  match a, b with
  | 𝔱𝔯𝔲𝔢,  𝔱𝔯𝔲𝔢  => 𝔱𝔯𝔲𝔢
  | 𝔱𝔯𝔲𝔢,  𝔣𝔞𝔩𝔰𝔢 => 𝔣𝔞𝔩𝔰𝔢
  | 𝔣𝔞𝔩𝔰𝔢, 𝔱𝔯𝔲𝔢  => 𝔣𝔞𝔩𝔰𝔢
  | 𝔣𝔞𝔩𝔰𝔢, 𝔣𝔞𝔩𝔰𝔢 => 𝔣𝔞𝔩𝔰𝔢
  end.

Infix "𝔞𝔫𝔡" := 𝔞𝔫𝔡 (at level 40, left associativity).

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

Theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪' (a b : 𝔅𝔬𝔬𝔩) : a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a.
Proof.
  destruct a.
  + destruct b; reflexivity.
  + destruct b; reflexivity.
Qed.

Theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪'' (a b : 𝔅𝔬𝔬𝔩) : a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a.
Proof.
  destruct a; destruct b; reflexivity.
Qed.

Definition 𝔬𝔯ₜ (a b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 :=
  match a, b with
  | 𝔱𝔯𝔲𝔢,  𝔱𝔯𝔲𝔢  => 𝔱𝔯𝔲𝔢
  | 𝔱𝔯𝔲𝔢,  𝔣𝔞𝔩𝔰𝔢 => 𝔱𝔯𝔲𝔢
  | 𝔣𝔞𝔩𝔰𝔢, 𝔱𝔯𝔲𝔢  => 𝔱𝔯𝔲𝔢
  | 𝔣𝔞𝔩𝔰𝔢, 𝔣𝔞𝔩𝔰𝔢 => 𝔣𝔞𝔩𝔰𝔢
  end.

Infix "𝔬𝔯ₜ" := 𝔬𝔯ₜ (at level 50, left associativity).

Definition 𝔬𝔯 (a b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 := 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b).

Infix "𝔬𝔯" := 𝔬𝔯 (at level 50, left associativity).

Theorem 𝔬𝔯_𝔠𝔬𝔪𝔪 (a b : 𝔅𝔬𝔬𝔩) : a 𝔬𝔯 b = b 𝔬𝔯 a.
Proof.
  unfold "𝔬𝔯".
  rewrite 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪.
  reflexivity.
Qed.

Theorem 𝔬𝔯ₜ_𝔬𝔯 (a b : 𝔅𝔬𝔬𝔩) : a 𝔬𝔯ₜ b = a 𝔬𝔯 b.
Proof.
  destruct a; destruct b; reflexivity.
Qed.

Inductive 𝔑𝔞𝔱 :=
  | 𝔷𝔢𝔯𝔬
  | 𝔰𝔲𝔠 (n : 𝔑𝔞𝔱).

Fixpoint 𝔞𝔡𝔡 (m n : 𝔑𝔞𝔱) : 𝔑𝔞𝔱 :=
  match n with
  | 𝔷𝔢𝔯𝔬  => m
  | 𝔰𝔲𝔠 k => 𝔰𝔲𝔠 (𝔞𝔡𝔡 m k)
  end.

Infix "+" := 𝔞𝔡𝔡.

Lemma 𝔞𝔡𝔡_𝔷𝔢𝔯𝔬 (m : 𝔑𝔞𝔱) : m + 𝔷𝔢𝔯𝔬 = m.
Proof.
  reflexivity.
Qed.

Lemma 𝔷𝔢𝔯𝔬_𝔞𝔡𝔡 (n : 𝔑𝔞𝔱) : 𝔷𝔢𝔯𝔬 + n = n.
Proof.
  induction n as [| nₚ IH].
  - reflexivity.
  - simpl. rewrite IH. reflexivity.
Qed.

Lemma 𝔰𝔲𝔠_𝔞𝔡𝔡 (m n : 𝔑𝔞𝔱) : 𝔰𝔲𝔠 m + n = 𝔰𝔲𝔠 (m + n).
Proof.
  induction n as [| nₚ IH].
  - reflexivity.
  - simpl. rewrite IH. reflexivity.
Qed.

Theorem 𝔞𝔡𝔡_𝔠𝔬𝔪𝔪 (m n : 𝔑𝔞𝔱) : m + n = n + m.
Proof.
  induction n as [| n IH].
  * simpl. rewrite 𝔷𝔢𝔯𝔬_𝔞𝔡𝔡. reflexivity.
  * simpl. rewrite 𝔰𝔲𝔠_𝔞𝔡𝔡. rewrite IH. reflexivity.
Qed.

Fixpoint 𝔩𝔢𝔰𝔰_𝔢𝔮 (m n : 𝔑𝔞𝔱) : 𝔅𝔬𝔬𝔩 :=
  match m, n with
  | 𝔷𝔢𝔯𝔬,   _      => 𝔱𝔯𝔲𝔢
  | 𝔰𝔲𝔠 _,  𝔷𝔢𝔯𝔬   => 𝔣𝔞𝔩𝔰𝔢
  | 𝔰𝔲𝔠 mₚ, 𝔰𝔲𝔠 nₚ => 𝔩𝔢𝔰𝔰_𝔢𝔮 mₚ nₚ
  end.

Infix "≤ᵇ" := 𝔩𝔢𝔰𝔰_𝔢𝔮 (at level 70).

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

Inductive 𝔏𝔢𝔰𝔰𝔈𝔮 : 𝔑𝔞𝔱 -> 𝔑𝔞𝔱 -> Prop :=
  | 𝔰𝔞𝔪𝔢 (n : 𝔑𝔞𝔱) : 𝔏𝔢𝔰𝔰𝔈𝔮 n n
  | 𝔰𝔱𝔢𝔭 (m n : 𝔑𝔞𝔱) : 𝔏𝔢𝔰𝔰𝔈𝔮 m n -> 𝔏𝔢𝔰𝔰𝔈𝔮 m (𝔰𝔲𝔠 n).

Infix "≤" := 𝔏𝔢𝔰𝔰𝔈𝔮 (at level 70).

Theorem 𝔩𝔢_𝔱𝔯𝔞𝔫𝔰 (m n k : 𝔑𝔞𝔱) : m ≤ n -> n ≤ k -> m ≤ k.
Proof.
  intros h₁ h₂.
  revert h₁.
  induction h₂ as [nₚ | nₚ kₚ hₚ IH].
  - intro h₁. exact h₁.
  - intro h₁. apply 𝔰𝔱𝔢𝔭. apply IH. exact h₁.
Qed.

Lemma 𝔷𝔢𝔯𝔬_𝔩𝔢 (n : 𝔑𝔞𝔱) : 𝔷𝔢𝔯𝔬 ≤ n.
Proof.
  induction n as [| n IH].
  - apply 𝔰𝔞𝔪𝔢.
  - apply 𝔰𝔱𝔢𝔭. exact IH.
Qed.

Lemma 𝔰𝔲𝔠_𝔩𝔢 (m n : 𝔑𝔞𝔱) : m ≤ n -> 𝔰𝔲𝔠 m ≤ 𝔰𝔲𝔠 n.
Proof.
  intro h.
  induction h as [nₚ | mₚ nₚ hₚ IH].
  - apply 𝔰𝔞𝔪𝔢.
  - apply 𝔰𝔱𝔢𝔭. exact IH.
Qed.

Theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔱𝔬_𝔩𝔢 (m n : 𝔑𝔞𝔱) : (m ≤ᵇ n) = 𝔱𝔯𝔲𝔢 -> m ≤ n.
Proof.
  revert n.
  induction m as [| m IH].
  - intros n h. apply 𝔷𝔢𝔯𝔬_𝔩𝔢.
  - intros n h.
    destruct n as [| n].
    + simpl in h. discriminate h.
    + simpl in h. apply 𝔰𝔲𝔠_𝔩𝔢. apply IH. exact h.
Qed.

Lemma 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔰𝔞𝔪𝔢 (n : 𝔑𝔞𝔱) : (n ≤ᵇ n) = 𝔱𝔯𝔲𝔢.
Proof.
  induction n as [| n IH].
  - reflexivity.
  - simpl. exact IH.
Qed.

Lemma 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔰𝔱𝔢𝔭 (m n : 𝔑𝔞𝔱) : (m ≤ᵇ n) = 𝔱𝔯𝔲𝔢 -> (m ≤ᵇ 𝔰𝔲𝔠 n) = 𝔱𝔯𝔲𝔢.
Proof.
  revert n.
  induction m as [| m IH].
  - intros n h. reflexivity.
  - intros n h.
    destruct n as [| n].
    + simpl in h. discriminate h.
    + simpl in h |- *. apply IH. exact h.
Qed.

Theorem 𝔩𝔢_𝔱𝔬_𝔩𝔢𝔰𝔰_𝔢𝔮 (m n : 𝔑𝔞𝔱) : m ≤ n -> (m ≤ᵇ n) = 𝔱𝔯𝔲𝔢.
Proof.
  intro h.
  induction h as [nₚ | mₚ nₚ hₚ IH].
  - apply 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔰𝔞𝔪𝔢.
  - apply 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔰𝔱𝔢𝔭. exact IH.
Qed.

Theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔦𝔣𝔣_𝔩𝔢 (m n : 𝔑𝔞𝔱) : (m ≤ᵇ n) = 𝔱𝔯𝔲𝔢 <-> m ≤ n.
Proof.
  split.
  - apply 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔱𝔬_𝔩𝔢.
  - apply 𝔩𝔢_𝔱𝔬_𝔩𝔢𝔰𝔰_𝔢𝔮.
Qed.
