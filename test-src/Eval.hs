{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Eval where
import GHC.Exts

data Syntax = Var Int# | Lam Syntax | App Syntax Syntax

combY :: Syntax
combY =
  let u = Lam (App (Var 1#) (App (Var 0#) (Var 0#)))
  in Lam (App u u)

church :: Int# -> Syntax
church n = Lam (Lam (go n))
  where
    go 0# = Var 0#
    go n = App (Var 1#) (go (n -# 1#))

chSuc :: Syntax
chSuc = Lam (Lam (Lam (App (Var 1#) (App (App (Var 2#) (Var 1#)) (Var 0#)))))

chPred :: Syntax
chPred = Lam (Lam (Lam
  (App (App (App (Var 2#)
    (Lam (Lam (App (Var 0#) (App (Var 1#) (Var 3#))))))
    (Lam (Var 1#)))
    (Lam (Var 0#)))))

true :: Syntax
true = Lam (Lam (Var 1#))

false :: Syntax
false = Lam (Lam (Var 0#))

isZero :: Syntax
isZero = Lam (App (App (Var 0#) (Lam false)) true)

chAdd :: Syntax
chAdd = Lam (Lam (Lam (Lam
  (App (App (Var 3#) (Var 1#)) (App (App (Var 2#) (Var 1#)) (Var 0#))))))

chSub :: Syntax
chSub = Lam (Lam (App (App (Var 0#) chPred) (Var 1#)))

chMul :: Syntax
chMul = Lam (Lam (Lam (Lam
  (App (App (Var 3#) (App (Var 2#) (Var 1#))) (Var 0#)))))

fact :: Syntax
fact = App combY (Lam (Lam (App (App (App isZero (Var 0#)) (church 1#))
  (App (App chMul (App (Var 1#) (App chPred (Var 0#)))) (Var 0#)))))

data Val = VInt Int# | Closure (Val -> Val)

unInt :: Val -> Int
unInt (VInt i) = I# i

vsuc :: Val -> Val
vsuc (VInt i) = VInt (i +# 1#)

vapp :: Val -> Val -> Val
vapp (Closure f) v = f v

unchurch :: Val -> Int
unchurch f = unInt (vapp (vapp f (Closure vsuc)) (VInt 0#))

type Env = [Val]
get :: Env -> Int# -> Val
get (v:vs) 0# = v
get (v:vs) n = get vs (n -# 1#)

eval :: Env -> Syntax -> Val
eval env s = case s of
  Var i -> get env i
  Lam f -> Closure (\v -> eval (v:env) f)
  App f t -> vapp (eval env f) (eval env t)

term :: Syntax
term = App fact (church 5#)

result :: Int
result = unchurch (eval [] term)
