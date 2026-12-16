module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Data.Holor
public import Mathlib.Order.CompleteLattice.Defs
public import Mathlib.Order.MinMax

/-! This file extends the Holor library from Mathlib. -/

public section

namespace HolorIndex

variable {ds : List ℕ} {d : ℕ}

instance instDecidableEq : DecidableEq (HolorIndex ds) := Subtype.instDecidableEq

/-- Prepend a new dimension to a `HolorIndex`. -/
def cons (i : Fin d) (is : HolorIndex ds) : HolorIndex (d :: ds) :=
  ⟨i :: is.1, List.Forall₂.cons i.isLt is.2⟩

/-- The finite set of all `HolorIndex`s for a given list of dimensions. -/
private def univ' : (ds : List ℕ) → Finset (HolorIndex ds)
  | [] => {⟨[], .nil⟩}
  | d :: ds => Finset.image₂ cons (.univ : Finset (Fin d)) (univ' ds)

@[no_expose]
instance instFintype : Fintype (HolorIndex ds) where
  elems := univ' ds
  complete := by
    induction ds with
    | nil =>
      rintro ⟨is, ⟨h⟩⟩
      exact Finset.insert_eq_self.mp rfl
    | cons d ds ih =>
      rintro ⟨is, (h)⟩
      cases h with
      | @cons a _ l _ ha hl =>
        dsimp [univ']
        rw [Finset.image₂]
        let a' : Fin d := ⟨a, ha⟩
        have ha' : a' ∈ Finset.univ := Finset.mem_univ a'
        let l' : HolorIndex ds := ⟨l, hl⟩
        have hl' : l' ∈ univ' ds := Finset.mem_coe.mp (ih l')
        exact Finset.mem_image.mpr ⟨⟨a', l'⟩, ⟨Finset.mk_mem_product ha' (ih l'), rfl⟩⟩

instance instFinite : Finite (HolorIndex ds) := by infer_instance

theorem length_val (is : HolorIndex ds) : is.val.length = ds.length :=
  is.property.length_eq

theorem val_lt (is : HolorIndex ds) {j : ℕ} (hj : j < ds.length) :
    is.val[j]'(is.length_val ▸ hj) < ds[j] :=
  is.property.get (is.length_val ▸ hj) hj

/-- Get the `j`th element of a `HolorIndex` as a `Fin`. -/
def toFin (is : HolorIndex ds) {j : ℕ} (hj : j < ds.length) : Fin (ds[j]) :=
  ⟨is.val[j]'(is.length_val ▸ hj), is.val_lt hj⟩

theorem singleton_val_lt (is : HolorIndex [d]) : is.val[0]'(by simp [length_val]) < d := by
  simpa using is.val_lt (Nat.zero_lt_succ _)

/-- Get the only element of a `HolorIndex` with one dimension as a `Fin`. -/
def singletonToFin {n : ℕ} (is : HolorIndex [n]) : Fin n :=
    is.toFin (Nat.zero_lt_succ _)

/-- Create a `HolorIndex [d]` from a `Fin d`. -/
def ofFin {d : ℕ} (i : Fin d) : HolorIndex [d] :=
  ⟨[i], List.Forall₂.cons i.isLt .nil⟩

end HolorIndex

namespace Holor

variable {α β γ : Type} {ds : List ℕ}

instance instDecidableEq [DecidableEq α] : DecidableEq (Holor α ds) :=
  Fintype.decidablePiFintype

/-- Create a `Holor` with a single element. -/
def const (a : α) : Holor α [1] := fun _ ↦ a

section order

instance instLE [LE α] : LE (Holor α ds) :=
  ⟨fun x y ↦ ∀ t, x t ≤ y t⟩

instance instLT [LT α] : LT (Holor α ds) :=
  ⟨fun x y ↦ ∀ t, x t < y t⟩

instance instDecidableLE [LE α] [DecidableLE α] : DecidableLE (Holor α ds) :=
  fun x y ↦ by
    letI : DecidablePred (fun t : HolorIndex ds ↦ x t ≤ y t) := fun _ ↦ inferInstance
    exact Fintype.decidableForallFintype

instance instDecidableLT [LT α] [DecidableLT α] : DecidableLT (Holor α ds) :=
  fun x y ↦ by
    let : DecidablePred (fun t : HolorIndex ds ↦ x t < y t) := fun _ ↦ inferInstance
    exact Fintype.decidableForallFintype

instance instPreorder [Preorder α] : Preorder (Holor α ds) :=
  inferInstanceAs <| Preorder (HolorIndex ds → α)

instance instPartialOrder [PartialOrder α] : PartialOrder (Holor α ds) :=
  inferInstanceAs <| PartialOrder (HolorIndex ds → α)

@[to_dual]
instance instSemilatticeSup [SemilatticeSup α] : SemilatticeSup (Holor α ds) where
  sup x y t := x t ⊔ y t
  le_sup_left _ _ _ := le_sup_left
  le_sup_right _ _ _ := le_sup_right
  sup_le _ _ _ hxy hyz t := sup_le (hxy t) (hyz t)

@[to_dual]
instance instSupSet [SupSet α] : SupSet (Holor α ds) where
  sSup s t := SupSet.sSup (s.image fun x ↦ x t)

@[to_dual]
lemma isLUB_app_of_isLUB [LE α] {s : Set (Holor α ds)} {x : Holor α ds}
    (hsx : IsLUB s x) (t : HolorIndex ds) : IsLUB (s.image fun y ↦ y t) (x t) := by
  classical
  constructor
  · rintro _ ⟨y, hy, rfl⟩
    exact hsx.left hy t
  · intro a ha
    let z : Holor α ds := fun u ↦ if u = t then a else x u
    have hz : ∀ y ∈ s, y ≤ z := by
      intro y hy u
      by_cases h : u = t
      · subst u
        simp only [z, reduceIte]
        exact ha (s.mem_image_of_mem (fun w ↦ w t) hy)
      · have := hsx.left hy u
        simp only [h, reduceIte, ge_iff_le, z]
        exact hsx.left hy u
    simpa [z] using hsx.right hz t

@[to_dual]
instance instOrderSupSet [Preorder α] [OrderSupSet α] : OrderSupSet (Holor α ds) where
  isLUB_sSup_of_isLUB s x hsx := by
    have ht (t : HolorIndex ds) := OrderSupSet.isLUB_sSup_of_isLUB _ _ (isLUB_app_of_isLUB hsx t)
    constructor
    · intro y hy t
      refine (ht t).left (s.mem_image_of_mem _ hy)
    · intro y hy t
      apply (ht t).right
      rintro x ⟨z, hz, rfl⟩
      exact hy hz t

@[to_dual]
instance instCompleteSemilatticeSup [CompleteSemilatticeSup α] :
    CompleteSemilatticeSup (Holor α ds) where
  isLUB_sSup s := by
    constructor
    · intro x hx t
      exact (isLUB_sSup (s.image fun y ↦ y t)).left ⟨x, hx, rfl⟩
    · intro x hx t
      apply (isLUB_sSup (s.image fun y ↦ y t)).right
      rintro y ⟨z, hz, rfl⟩
      exact hx hz t

instance instLattice [Lattice α] : Lattice (Holor α ds) :=
  inferInstanceAs <| Lattice (HolorIndex ds → α)

@[to_dual]
instance instTop [Top α] : Top (Holor α ds) :=
  ⟨fun _ => ⊤⟩

@[to_dual]
instance instOrderTop [LE α] [OrderTop α] : OrderTop (Holor α ds) :=
  inferInstanceAs <| OrderTop (HolorIndex ds → α)

instance instBoundedOrder [LE α] [BoundedOrder α] : BoundedOrder (Holor α ds) :=
  inferInstanceAs <| BoundedOrder (HolorIndex ds → α)

instance instCompleteLattice [CompleteLattice α] : CompleteLattice (Holor α ds) where

end order

section constructors

/-- Construct a Holor from a Vector. -/
def ofVector {n : ℕ} (xs : Vector α n) : Holor α [n] :=
    fun t ↦ xs.get t.singletonToFin

/-- Construct a Holor from a Matrix. -/
def ofMatrix {n m : ℕ} (xs : Matrix (Fin n) (Fin m) α) : Holor α [n, m] :=
    fun t ↦ xs (t.toFin (Nat.zero_lt_succ _)) (t.toFin (Nat.one_lt_succ_succ _))

end constructors


section HadamardMul

/-- The Hadamard product of two holors of the same type is the pointwise product. -/
def HadamardMul [Mul α] (x : Holor α ds) (y : Holor α ds) : Holor α ds := fun t ↦ x t * y t

@[inherit_doc] scoped infixl:70 " ⊙ " => HadamardMul

variable (x y z w : Holor α ds)

@[simp]
theorem hadamard_apply [Mul α] (t : HolorIndex ds) : (x ⊙ y) t = x t * y t := by rfl

theorem hadamard_comm [CommMagma α] : x ⊙ y = y ⊙ x :=
  funext fun _ ↦ mul_comm _ _

theorem hadamard_assoc [Semigroup α] : x ⊙ y ⊙ z = x ⊙ (y ⊙ z) :=
  funext fun _ ↦ Semigroup.mul_assoc _ _ _

theorem hadamard_add [Mul α] [Add α] [LeftDistribClass α] : x ⊙ (y + z) = x ⊙ y + x ⊙ z :=
  funext fun _ ↦ left_distrib _ _ _

theorem add_hadamard [Mul α] [Add α] [RightDistribClass α] : (y + z) ⊙ x = y ⊙ x + z ⊙ x :=
  funext fun _ ↦ right_distrib _ _ _

theorem smul_hadamard [Semigroup α] (k : α) : (k • x) ⊙ y = k • (x ⊙ y) :=
  funext fun _ ↦ Semigroup.mul_assoc _ _ _

theorem hadamard_smul [CommSemigroup α] (k : α) : x ⊙ (k • y) = k • (x ⊙ y) :=
  funext fun _ ↦ mul_left_comm _ _ _

@[simp]
theorem hadamard_zero [MulZeroClass α] : x ⊙ (0 : Holor α ds) = 0 :=
  funext fun _ ↦ MulZeroClass.mul_zero _

@[simp]
theorem zero_hadamard [MulZeroClass α] : (0 : Holor α ds) ⊙ x = 0 :=
  funext fun _ ↦ MulZeroClass.zero_mul _

theorem hadamard_mul_hadamard_comm [CommSemigroup α] :
    (mul x y) ⊙ (mul z w) = mul (x ⊙ z) (y ⊙ w) :=
  funext fun _ ↦ mul_mul_mul_comm _ _ _ _

end HadamardMul

section PointwiseOps

/-- Apply any binary operation pointwise to two holors. -/
def pointwise (x : Holor α ds) (y : Holor β ds) (f : α → β → γ) : Holor γ ds :=
  fun t ↦ f (x t) (y t)

/-- `≤` applied pointwise to two holors. -/
def pointwiseLE [LE α] [DecidableLE α] (x y : Holor α ds) : Holor Bool ds :=
  x.pointwise y (fun a b ↦ decide (a ≤ b))

/-- `<` applied pointwise to two holors. -/
def pointwiseLT [LT α] [DecidableLT α] (x y : Holor α ds) : Holor Bool ds :=
  x.pointwise y (fun a b ↦ decide (a < b))

/-- `==` applied pointwise to two holors. -/
def pointwiseEq [DecidableEq α] (x y : Holor α ds) : Holor Bool ds :=
  x.pointwise y BEq.beq

/-- `!=` applied pointwise to two holors. -/
def pointwiseNe [DecidableEq α] (x y : Holor α ds) : Holor Bool ds :=
  x.pointwise y bne

/-- `&&` applied pointwise to two holors. -/
def pointwiseAnd (x y : Holor Bool ds) : Holor Bool ds :=
  x.pointwise y and

/-- `||` applied pointwise to two holors. -/
def pointwiseOr (x y : Holor Bool ds) : Holor Bool ds :=
  x.pointwise y or

/-- `not` applied pointwise to a holor. -/
def pointwiseNot (x : Holor Bool ds) : Holor Bool ds :=
  fun t ↦ not (x t)

/-- `/` applied pointwise to two holors. -/
def pointwiseDiv [Div α] (x y : Holor α ds) : Holor α ds :=
  x.pointwise y Div.div

/-- `^ t` applied pointwise to a holor. -/
def pointwisePow [Pow α β] (x : Holor α ds) (y : β) : Holor α ds :=
  fun t ↦ x t ^ y

/-- `log` applied pointwise to a holor. -/
noncomputable def pointwiseLog (x : Holor ℝ ds) : Holor ℝ ds :=
  fun t ↦ (x t).log

/-- `exp` applied pointwise to a holor. -/
noncomputable def pointwiseExp (x : Holor ℝ ds) : Holor ℝ ds :=
  fun t ↦ (x t).exp

end PointwiseOps

section ReduceOps

/-- Fold a commutative and associative binary operation over a holor. -/
def fold (op : α → α → α) [Std.Commutative op] [Std.Associative op] (init : α) {ds : List ℕ}
    (x : Holor α ds) : α :=
  Finset.univ.fold op init x

/-- The `&&` off all elements in a holor. -/
def reduceAnd (x : Holor Bool ds) : Bool := x.fold and true

/-- The `||` off all elements in a holor. -/
def reduceOr (x : Holor Bool ds) : Bool := x.fold or false

/-- The sum of all elements in a holor. -/
def reduceAdd [AddCommMonoid α] (x : Holor α ds) : α :=
  ∑ t, x t

/-- The product of all elements in a holor. -/
def reduceMul [CommMonoid α] (x : Holor α ds) : α :=
  ∏ t, x t

/-- The minimum element in a holor. -/
def reduceMin [LinearOrder α] [BoundedOrder α] (x : Holor α ds) : α :=
  x.fold min ⊤

/-- The maximum element in a holor. -/
def reduceMax [LinearOrder α] [BoundedOrder α] (x : Holor α ds) : α :=
  x.fold max ⊥

end ReduceOps

end Holor
