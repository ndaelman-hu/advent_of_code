import Data.Number.Extended

-- ━━━ Monoid (T) ━━━
-- Carrier: 
-- Operation: (<>) :  →  → 
-- Identity: mempty : 
--
-- Laws (extend Semigroup):
--   (assoc)   ∀ a b c. (a <> b) <> c ≡ a <> (b <> c)
--   (left-id) ∀ a. mempty <> a ≡ a
--   (right-id)∀ a. a <> mempty ≡ a
--   (mconcat) ∀ xs. mconcat xs ≡ foldr (<>) mempty xs

newtype Batch  = Batch [Integer] -- ranked in decreasing order

instance Semigroup Batch where
  (Batch xs <> Batch ys) = Batch [if x >= y then x else y | xs -> x, ys -> y]

instance Monoid Batch where
  mempty = Batch [NegInf..NegInf] 

prop_monoid_assoc :: (Eq , Show , Semigroup ) => Gen  -> Property
prop_monoid_assoc gen = property $ do
  a <- forAll gen; b <- forAll gen; c <- forAll gen
  (a <> b) <> c === a <> (b <> c)

prop_monoid_left_id :: (Eq , Show , Monoid ) => Gen  -> Property
prop_monoid_left_id gen = property $ do
  a <- forAll gen
  mempty <> a === a

prop_monoid_right_id :: (Eq , Show , Monoid ) => Gen  -> Property
prop_monoid_right_id gen = property $ do
  a <- forAll gen
  a <> mempty === a

prop_semigroup_assoc :: (Eq , Show ) => Gen  -> Property
prop_semigroup_assoc gen = property $ do
  a <- forAll gen
  b <- forAll gen
  c <- forAll gen
  (a <> b) <> c === a <> (b <> c)
