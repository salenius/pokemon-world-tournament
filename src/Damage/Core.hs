module Damage.Core where

data Damage =
  Damage Double
  | Modified Modif Damage


data Modif =
  SuperEffective
  | Effective
  | NotVeryEffective
  | Ineffective
  | IsCritical
  | UserConsumedItem
  | TargetConsumedItem



instance Semigroup Damage where
  (<>) = (*#)

(*#) :: Damage -> Damage -> Damage
Damage a *# Damage b = Damage $ a * b
Modified m a *# Damage b = Modified m (a *# Damage b)
Damage a *# Modified m b = Modified m (Damage a *# b)
Modified m a *# Modified n b = Modified m . Modified n $ a *# b

infixl 6 *#

(+#) :: Damage -> Damage -> Damage
Damage a +# Damage b = Damage $ a * b
Modified m a +# Damage b = Modified m (a +# Damage b)
Damage a +# Modified m b = Modified m (Damage a +# b)
Modified m a +# Modified n b = Modified m . Modified n $ a +# b

infixl 5 +#

instance Monoid Damage where
  mempty = Damage 1

data FLevel =
  TopLevel Damage
  | Core

type CriticalHit = Bool

data Component =
  UserLevel
  | Basepower
  | Attack CriticalHit
  | Defense CriticalHit
  | TargetCount
  | ParentalBond
  | Weather
  | GlaiveRush
  | Critical CriticalHit
  | Random
  | STAB
  | TypeEffect
  | Burn 
  | Other
  | ZMove
  | Terashield

formula :: (Component -> Damage) -> CriticalHit -> Damage
formula f ch = go (f TypeEffect) (TopLevel (f TypeEffect))
  where
    go (Modified Ineffective _) (TopLevel _) = Damage 0
    go (Modified _ e) (TopLevel d) = go e (TopLevel d)
    go _ (TopLevel e) = go e Core 
      <> f TargetCount 
      <> f ParentalBond
      <> f Weather
      <> f GlaiveRush
      <> f (Critical ch)
      <> f Random
      <> f STAB
      <> f Burn
      <> e
      <> f Other
      <> f ZMove
      <> f Terashield
    go _ Core = 
      Damage 2
      <> f UserLevel
      <> Damage (1/5)
      +# Damage 2
      <> f Basepower
      <> f (Attack ch)
      <> f (Defense ch)
      <> Damage (1/50)
      +# Damage 2
