module Part4.Tasks where

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a

infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
  reverse (reversed lst)
  where
    reversed REmpty = []
    reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist a = listToRlistRec REmpty a
  where
    listToRlistRec res [] = res
    listToRlistRec res (h : t) = listToRlistRec (res :< h) t

-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
  show a = "[" ++ showRec a ++ "]"
    where
      showRec REmpty = ""
      showRec (REmpty :< a) = show a
      showRec (t :< h) = showRec t ++ "," ++ show h

instance (Eq a) => Eq (ReverseList a) where
  (==) REmpty REmpty = True
  (==) (leftT :< leftH) REmpty = False
  (==) REmpty (rightT :< rightH) = False
  (==) (leftT :< leftH) (rightT :< rightH) = if leftH == rightH then leftT == rightT else False

instance Semigroup (ReverseList a) where
  (<>) a b = case b of
    REmpty -> a
    t :< h -> (a <> t) :< h

instance Monoid (ReverseList a) where
  mempty = REmpty

instance Functor ReverseList where
  fmap f REmpty = REmpty
  fmap f (t :< h) = (fmap f t) :< f h

instance Applicative ReverseList where
  pure a = REmpty :< a
  (<*>) REmpty a = REmpty
  (<*>) (funcT :< funcH) a = (funcT <*> a) <> (fmap funcH a)

instance Monad ReverseList where
  return = pure
  (>>=) REmpty f = REmpty
  (>>=) (t :< h) f = (t >>= f) <> f h
