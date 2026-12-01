inductive 𝔅𝔬𝔬𝔩 where
  | 𝔱𝔯𝔲𝔢
  | 𝔣𝔞𝔩𝔰𝔢

def 𝔫𝔬𝔱 : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
  | .𝔱𝔯𝔲𝔢  => .𝔣𝔞𝔩𝔰𝔢
  | .𝔣𝔞𝔩𝔰𝔢 => .𝔱𝔯𝔲𝔢

theorem 𝔫𝔬𝔱_𝔫𝔬𝔱 : (a : 𝔅𝔬𝔬𝔩) → 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a
  | .𝔱𝔯𝔲𝔢  => rfl
  | .𝔣𝔞𝔩𝔰𝔢 => rfl

theorem 𝔫𝔬𝔱_𝔫𝔬𝔱' : ∀ (a : 𝔅𝔬𝔬𝔩), 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a := by
  intro a
  cases a
  · rfl
  · rfl

#print 𝔫𝔬𝔱_𝔫𝔬𝔱'

theorem 𝔫𝔬𝔱_𝔫𝔬𝔱'' : ∀ a, 𝔫𝔬𝔱 (𝔫𝔬𝔱 a) = a := by
  intro a
  cases a
  · rfl
  · rfl

def 𝔞𝔫𝔡 : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
  | .𝔱𝔯𝔲𝔢,  .𝔱𝔯𝔲𝔢  => .𝔱𝔯𝔲𝔢
  | .𝔱𝔯𝔲𝔢,  .𝔣𝔞𝔩𝔰𝔢 => .𝔣𝔞𝔩𝔰𝔢
  | .𝔣𝔞𝔩𝔰𝔢, .𝔱𝔯𝔲𝔢  => .𝔣𝔞𝔩𝔰𝔢
  | .𝔣𝔞𝔩𝔰𝔢, .𝔣𝔞𝔩𝔰𝔢 => .𝔣𝔞𝔩𝔰𝔢

infixl:70 " 𝔞𝔫𝔡 " => 𝔞𝔫𝔡

theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪 : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a := by
  intro a b
  cases a
  · cases b
    · rfl
    · rfl
  · cases b
    · rfl
    · rfl

theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪' : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a := by
  intro a b
  cases a
  · cases b <;> rfl
  · cases b <;> rfl

theorem 𝔞𝔫𝔡_𝔠𝔬𝔪𝔪'' : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔞𝔫𝔡 b = b 𝔞𝔫𝔡 a := by
  intro a b
  cases a <;> cases b <;> rfl

def 𝔬𝔯ₜ : 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩 → 𝔅𝔬𝔬𝔩
  | .𝔱𝔯𝔲𝔢,  .𝔱𝔯𝔲𝔢  => .𝔱𝔯𝔲𝔢
  | .𝔱𝔯𝔲𝔢,  .𝔣𝔞𝔩𝔰𝔢 => .𝔱𝔯𝔲𝔢
  | .𝔣𝔞𝔩𝔰𝔢, .𝔱𝔯𝔲𝔢  => .𝔱𝔯𝔲𝔢
  | .𝔣𝔞𝔩𝔰𝔢, .𝔣𝔞𝔩𝔰𝔢 => .𝔣𝔞𝔩𝔰𝔢

infixl:65 " 𝔬𝔯ₜ " => 𝔬𝔯ₜ

def 𝔬𝔯 (a b : 𝔅𝔬𝔬𝔩) : 𝔅𝔬𝔬𝔩 := 𝔫𝔬𝔱 (𝔫𝔬𝔱 a 𝔞𝔫𝔡 𝔫𝔬𝔱 b)

infixl:65 " 𝔬𝔯 " => 𝔬𝔯

theorem 𝔬𝔯_𝔠𝔬𝔪𝔪 : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔬𝔯 b = b 𝔬𝔯 a := by
  intro a b
  unfold «𝔬𝔯»
  rw [𝔞𝔫𝔡_𝔠𝔬𝔪𝔪]

theorem 𝔬𝔯ₜ_𝔬𝔯 : ∀ (a b : 𝔅𝔬𝔬𝔩), a 𝔬𝔯ₜ b = a 𝔬𝔯 b := by
  intro a b
  cases a <;> cases b <;> rfl

inductive 𝔑𝔞𝔱 where
  | 𝔷𝔢𝔯𝔬
  | 𝔰𝔲𝔠 (n : 𝔑𝔞𝔱)

def 𝔞𝔡𝔡 : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → 𝔑𝔞𝔱
  | m, .𝔷𝔢𝔯𝔬  => m
  | m, .𝔰𝔲𝔠 n => .𝔰𝔲𝔠 (𝔞𝔡𝔡 m n)

infixl:65 " + " => 𝔞𝔡𝔡

theorem 𝔞𝔡𝔡_𝔷𝔢𝔯𝔬 : ∀ (m : 𝔑𝔞𝔱), m + 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 = m := by
  intro m
  rfl

theorem 𝔷𝔢𝔯𝔬_𝔞𝔡𝔡 : ∀ (n : 𝔑𝔞𝔱), 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 + n = n := by
  intro n
  induction n with
  | 𝔷𝔢𝔯𝔬 => rfl
  | 𝔰𝔲𝔠 nₚ ih =>
      simp only [𝔞𝔡𝔡]
      simp only [ih]

theorem 𝔰𝔲𝔠_𝔞𝔡𝔡 : ∀ (m n : 𝔑𝔞𝔱), 𝔑𝔞𝔱.𝔰𝔲𝔠 m + n = 𝔑𝔞𝔱.𝔰𝔲𝔠 (m + n) := by
  intro m n
  induction n with
  | 𝔷𝔢𝔯𝔬 => rfl
  | 𝔰𝔲𝔠 nₚ ih =>
      simp only [𝔞𝔡𝔡]
      simp only [ih]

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

def 𝔩𝔢𝔰𝔰_𝔢𝔮 : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → 𝔅𝔬𝔬𝔩
  | .𝔷𝔢𝔯𝔬,  _      => .𝔱𝔯𝔲𝔢
  | .𝔰𝔲𝔠 _, .𝔷𝔢𝔯𝔬  => .𝔣𝔞𝔩𝔰𝔢
  | .𝔰𝔲𝔠 m, .𝔰𝔲𝔠 n => 𝔩𝔢𝔰𝔰_𝔢𝔮 m n

infix:50 " ≤ᵇ " => 𝔩𝔢𝔰𝔰_𝔢𝔮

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

inductive 𝔏𝔢𝔰𝔰𝔈𝔮 : 𝔑𝔞𝔱 → 𝔑𝔞𝔱 → Prop where
  | 𝔰𝔞𝔪𝔢 {n : 𝔑𝔞𝔱} : 𝔏𝔢𝔰𝔰𝔈𝔮 n n
  | 𝔰𝔱𝔢𝔭 {m n : 𝔑𝔞𝔱} : 𝔏𝔢𝔰𝔰𝔈𝔮 m n → 𝔏𝔢𝔰𝔰𝔈𝔮 m (.𝔰𝔲𝔠 n)

infix:50 " ≤ " => 𝔏𝔢𝔰𝔰𝔈𝔮

theorem 𝔩𝔢_𝔱𝔯𝔞𝔫𝔰 : ∀ {m n k : 𝔑𝔞𝔱}, m ≤ n → n ≤ k → m ≤ k := by
  intro m n k h₁ h₂
  induction h₂ with
  | 𝔰𝔞𝔪𝔢 => exact h₁
  | 𝔰𝔱𝔢𝔭 _ ih => exact 𝔏𝔢𝔰𝔰𝔈𝔮.𝔰𝔱𝔢𝔭 ih

theorem 𝔷𝔢𝔯𝔬_𝔩𝔢 : ∀ (n : 𝔑𝔞𝔱), 𝔑𝔞𝔱.𝔷𝔢𝔯𝔬 ≤ n := by
  intro n
  induction n with
  | 𝔷𝔢𝔯𝔬 => exact 𝔏𝔢𝔰𝔰𝔈𝔮.𝔰𝔞𝔪𝔢
  | 𝔰𝔲𝔠 n ih => exact 𝔏𝔢𝔰𝔰𝔈𝔮.𝔰𝔱𝔢𝔭 ih

theorem 𝔰𝔲𝔠_𝔩𝔢 : ∀ {m n : 𝔑𝔞𝔱}, m ≤ n → 𝔑𝔞𝔱.𝔰𝔲𝔠 m ≤ 𝔑𝔞𝔱.𝔰𝔲𝔠 n := by
  intro m n h
  induction h with
  | 𝔰𝔞𝔪𝔢 => exact 𝔏𝔢𝔰𝔰𝔈𝔮.𝔰𝔞𝔪𝔢
  | 𝔰𝔱𝔢𝔭 _ ih => exact 𝔏𝔢𝔰𝔰𝔈𝔮.𝔰𝔱𝔢𝔭 ih

theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔱𝔬_𝔩𝔢 : ∀ (m n : 𝔑𝔞𝔱), (m ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 → m ≤ n := by
  intro m
  induction m with
  | 𝔷𝔢𝔯𝔬 =>
      intro n _
      exact 𝔷𝔢𝔯𝔬_𝔩𝔢 n
  | 𝔰𝔲𝔠 m ih =>
      intro n h
      cases n
      · simp only [𝔩𝔢𝔰𝔰_𝔢𝔮] at h
        contradiction
      · simp only [𝔩𝔢𝔰𝔰_𝔢𝔮] at h
        exact 𝔰𝔲𝔠_𝔩𝔢 (ih _ h)

theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔰𝔞𝔪𝔢 : ∀ (n : 𝔑𝔞𝔱), (n ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 := by
  intro n
  induction n with
  | 𝔷𝔢𝔯𝔬 => rfl
  | 𝔰𝔲𝔠 n ih =>
      simp only [𝔩𝔢𝔰𝔰_𝔢𝔮]
      exact ih

theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔰𝔱𝔢𝔭 : ∀ (m n : 𝔑𝔞𝔱),
    (m ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 → (m ≤ᵇ 𝔑𝔞𝔱.𝔰𝔲𝔠 n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 := by
  intro m
  induction m with
  | 𝔷𝔢𝔯𝔬 =>
      intro n _
      rfl
  | 𝔰𝔲𝔠 m ih =>
      intro n h
      cases n
      · simp only [𝔩𝔢𝔰𝔰_𝔢𝔮] at h
        contradiction
      · simp only [𝔩𝔢𝔰𝔰_𝔢𝔮] at h ⊢
        exact ih _ h

theorem 𝔩𝔢_𝔱𝔬_𝔩𝔢𝔰𝔰_𝔢𝔮 : ∀ {m n : 𝔑𝔞𝔱}, m ≤ n → (m ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 := by
  intro m n h
  induction h with
  | 𝔰𝔞𝔪𝔢 => exact 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔰𝔞𝔪𝔢 _
  | 𝔰𝔱𝔢𝔭 _ ih => exact 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔰𝔱𝔢𝔭 _ _ ih

theorem 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔦𝔣𝔣_𝔩𝔢 : ∀ (m n : 𝔑𝔞𝔱), (m ≤ᵇ n) = 𝔅𝔬𝔬𝔩.𝔱𝔯𝔲𝔢 ↔ m ≤ n := by
  intro m n
  constructor
  · exact 𝔩𝔢𝔰𝔰_𝔢𝔮_𝔱𝔬_𝔩𝔢 m n
  · exact 𝔩𝔢_𝔱𝔬_𝔩𝔢𝔰𝔰_𝔢𝔮
