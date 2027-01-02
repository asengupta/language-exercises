import Data.Kind (Type)

newtype MyST s a = ST (s -> [(a, s)])
app (ST fn) state = fn state

instance Functor (MyST s) where
  fmap g (ST fn) = ST (\inp -> case (fn inp) of
                              [] -> []
                              [(v, s')] -> [(g v, s')]
                      )
someST2 = ST (\s -> case s of
                      0 -> []
                      _ -> [(s, s-1)])

many::Alternate f => f a -> f [a]
many st = alternative (pure (:) <*> st <*> many st) (pure [])

instance Applicative (MyST s) where
  pure x = ST (\s -> [(x, s)])
  sf <*> sx = ST(\inp -> case (app sf inp) of
                      [] -> []
                      [(fv, fs)] -> app (fv <$> sx) fs
      )

class Applicative t => Alternate (t::Type -> Type) where
  empty::t a
  alternative::t a -> t a -> t a

instance Alternate (MyST s) where
    empty = ST (\_ -> [])
    alternative lhs rhs = ST (\inp ->
                              case (app lhs inp) of
                                [] -> app rhs inp
                                res -> res
                           )

main = print (app (many someST2) 5)
