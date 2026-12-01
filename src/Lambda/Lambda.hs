module Lambda.Lambda where

data Term
  = TmVar Int
  | TmAbs Term
  | TmApp Term Term
  deriving (Eq, Show)

eval1 :: Term -> Maybe Term
-- E-AppAbs
eval1 (TmApp (TmAbs t12) v2)
  | isVal v2 = Just (termSubstTop v2 t12)
-- E-App2
eval1 (TmApp v1 t2)
  | isVal v1 = (\t2' -> TmApp v1 t2') <$> eval1 t2
-- E-App1
eval1 (TmApp t1 t2) = (\t1' -> TmApp t1' t2) <$> eval1 t1
eval1 _ = Nothing

-- 値はラムダ抽象のみ
isVal :: Term -> Bool
isVal (TmAbs _) = True
isVal _ = False

-- d 個シフト: ↑d (t)
-- 自由変数だけを d ずらす (TAPL 定義 6.2.1)
termShift :: Int -> Term -> Term
termShift d = walk 0
 where
  walk :: Int -> Term -> Term
  walk c (TmVar x) = if x >= c then TmVar (x + d) else TmVar x
  walk c (TmAbs t1) = TmAbs (walk (c + 1) t1)
  walk c (TmApp t1 t2) = TmApp (walk c t1) (walk c t2)

-- 代入: termSubst j s t = [j ↦ s] t (TAPL 定義 6.2.4)
-- t のすべての j を s に置き換える
termSubst :: Int -> Term -> Term -> Term
termSubst j s = walk 0
 where
  -- c は外側から何番目の抽象か
  walk :: Int -> Term -> Term
  walk c (TmVar x) =
    if x == j + c -- 置き換える変数名と一致するか
      then termShift c s -- 抽象の内側に入った分 s をシフトする
      else TmVar x -- 置き換えない場合
  walk c (TmAbs t1) = TmAbs (walk (c + 1) t1)
  walk c (TmApp t1 t2) = TmApp (walk c t1) (walk c t2)

-- β簡約用の代入: termSubstTop s t = ↑-1 ([0 ↦ ↑1 (s)] t)。
termSubstTop :: Term -> Term -> Term
termSubstTop s t = termShift (-1) (termSubst 0 (termShift 1 s) t)

-- 正規形 (値または行き詰まり) になるまで評価する
eval :: Term -> Term
eval t = maybe t eval (eval1 t)

-- 評価の各ステップを最初の項から順に並べる
evalSteps :: Term -> [Term]
evalSteps t = t : maybe [] evalSteps (eval1 t)
