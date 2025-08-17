{-# LANGUAGE TemplateHaskell, PatternSynonyms, DeriveFunctor, ViewPatterns, LambdaCase #-}

module Damage.Core where

import Control.Monad.Free
import GHC.Generics (Generic)
import GHC.Event (Lifetime(MultiShot))

data BattleState a = BS {
  user :: Pokemon a UserInfo
  , move :: Move a
  , target :: Pokemon a TargetInfo
  , field :: Field
  , damageCalc :: DamageCalc
} deriving (Eq,Ord,Show)

data DamageCalc = DC {
  generation :: Generation
  , typeEffect :: Double 
  , targetCount :: Int
  , criticalProb :: CriticalProb
} deriving (Eq,Ord,Show)

data Generation = 
  GenV
  | GenVI
  | GenVII
  | GenVIIIPlus
  deriving (Eq,Ord,Show,Enum,Bounded)

data Field = F {
  weather :: Weather
  , terrain :: Terrain
  , battleType :: BattleType
  , userAllies :: Allies
  , targetAllies :: Allies
} deriving (Eq,Ord,Show)

data Allies = A {
  friendGuardOn :: Bool
} deriving (Eq,Ord,Show)

data Terrain = 
  NoTerrain
  deriving (Eq,Show,Ord,Enum,Bounded)

data Weather =
  NoWeather
  | OtherWeather
  | Rainy
  | Sunny
  | Sandstorm
  deriving (Eq,Ord,Show,Enum,Bounded)

isRainy, isSunny, isSandstorm :: Weather -> Bool
isRainy Rainy = True
isRainy _ = False
isSunny Sunny = True
isSunny _ = False
isSandstorm Sandstorm = True
isSandstorm _ = False


data BattleType =
  SingleBattle
  | OtherBattleType
  deriving (Eq,Ord,Show,Enum,Bounded)

data CriticalProb = 
  NeverCriticalHit 
  | CriticalHitProb Double
  | AlwaysCriticalHit
  deriving (Eq,Ord,Show)

data Pokemon a b = Pokemon {
  species :: Species
  , ability :: Ability
  , heldItem :: Maybe (HeldItem a)
  , pokemonType :: [a]
  , volatileStatus :: VolatileStatus
  , stats :: Stats
  , info :: b
} deriving (Eq,Ord,Show)

data Species = 
  OtherSpecies
  deriving (Eq,Ord,Show)

data UserInfo = UI {
  level :: Level
} deriving (Eq,Show,Ord)

data Level =
  Level Double
  | Level' Double
  deriving (Eq,Ord,Show)

data TargetInfo = TI {
  semiInvulnerable :: SemiInvulnerable
  , usedGlaiveRush :: Bool
  , hasLightScreenOn :: Bool
  , hasReflectOn :: Bool
  , hasAuroraVeilOn :: Bool
} deriving (Eq,Show,Ord)

data SemiInvulnerable = 
  NoSI
  | Underwater
  | Underground
  | HighUp
  deriving (Eq,Ord,Show,Enum,Bounded)

data Move a = Move {
  name :: MoveName
  , bp :: Basepower
  , moveType :: a
  , category :: Category
  , mvDetails :: MvDetails
} deriving (Eq,Ord,Show)

data MvDetails = MVD {
  makesContact :: Contact
  , isSoundBasedMove :: Bool
} deriving (Eq,Ord,Show)

data MoveName = 
  OtherMove
  | Surf
  | Whirlpool
  | Earthquake
  | Magnitude 
  | Facade
  | ParentalBond Int
  | CollisionCourse
  | ElectroDrift
  deriving (Eq,Ord,Show)

data Basepower =
  NoBasepower
  | OneBasepower
  | BP Double
  | MultipliesWithOutItem Double Double
  deriving (Eq,Ord,Show)


data Category = 
  Physical
  | Special 
  deriving (Eq,Ord,Show,Enum,Bounded)

data Contact =
  NoContact
  | MakesContact
  deriving (Eq,Ord,Show,Enum,Bounded)

data VolatileStatus =
  NoStatus
  | OtherStatus
  | Burned
  | ThawingOut
  deriving (Eq,Ord,Show,Enum,Bounded)

data HeldItem t =
  OtherItem
  | Gem t
  | Berry t
  | ExpertBelt
  | LifeOrb
  deriving (Eq,Ord,Show)

data Ability =
  OtherAbility
  | Sniper
  | Guts
  | MarvelScale
  | MultiScale
  | ShadowShield
  | Fluffy
  | Adaptability
  | PunkRock
  | IceScales
  | SolidRock
  | Filter
  | PrismArmor
  | NeuroForce
  | TintedLens
  deriving (Eq,Ord,Show,Enum,Bounded)

isAdaptability, isMultiScale, isShadowShield :: Ability -> Bool
isMultiScale MultiScale = True
isMultiScale _ = False
isShadowShield ShadowShield = True
isShadowShield _ = False
isAdaptability Adaptability = True
isAdaptability _ = False

data Stats = Stats {
  hpStats :: HPStats
  , adStats :: ADStats
  , adStatChanges :: ADStatChanges
} deriving (Eq,Ord,Show)

data HPStats = HP {
  current :: Double
  , maximumOf :: Double
} deriving (Eq,Ord,Show)

type ADStats = StatChart

type ADStatChanges = StatChart

data StatChart = SC {
  attack, defense, spAttack, spDefense :: Double
} deriving (Eq,Ord,Show)

-- Decision: basepower, critical hit probability, Foul Play effect on stat use, and type advantage are calculated prior to this.
-- Only thing to count is that the basepower may depend on randomness or user holding an item, so there
-- is that element
--
pattern UserHasGem a b <- UserAndMove (Item (Gem a)) (MoveType b) 
pattern ZeroDamage <- BS _ _ _ _ (DC _ 0 _ _)
pattern TypeAdvantageBerry eff mvt bt <- BS _ (MoveType mvt) (Item (Berry bt)) _ (TypeEffectCalc eff)
pattern UserHasSniper <- UserAndMove (Ability Sniper) _
pattern STAB t v a <- UserAndMove (AbilityAndType a v) (MoveType t)
pattern CriticalHitCalc p <- BS _ _ _ _ (CriticalHit (CriticalHitProb p))
pattern AlwaysCritical g <- BS _ _ _ _ (DC g _ _ AlwaysCriticalHit)
pattern NeverCritical <- BS _ _ _ _ (CriticalHit NeverCriticalHit)
pattern UserHasGuts c t <- UserAndMove (AbilityAndStatus Guts t) (MoveCategory c)
pattern TargetHasMarvelScale c t <- MoveAndTarget (MoveCategory c) (AbilityAndStatus MarvelScale t)
pattern BasepowerIs a <- BS _ (BasepowerAndCategory (BP a) _) _ _ (TCount 0)
pattern ManyTargets <- BS _ _ _ _ (TCount ((<) 1 -> True))
pattern Ratio c a sa d sd <- BS (AttackStats a sa) (MoveCategory c) (DefenseStats d sd) _ (TCount 0)
pattern UserLevel l <- BS (level . info -> Level' l) _ _ _ (TCount 0) 
pattern TargetUsedGlaiveRushPreviousTurn <- BS _ _ (usedGlaiveRush . info -> True) _ _
pattern ParentalBondSecond g <- BS _ (name -> ParentalBond 2) _ _ (generation -> g)
pattern Weather w t <- BS _ (MoveType t) _ (weather -> w) _
pattern UsedFacade t g <- BS (AbilityAndStatus _ t) _ _ _ (generation -> g)
pattern UsedEarthquake si <- SIMove Earthquake si
pattern UsedMagnitude si <- SIMove Magnitude si
pattern UsedSurf si <- SIMove Surf si
pattern UsedWhirlpool si <- SIMove Whirlpool si
pattern UserStatus t c <- BS (AbilityAndStatus _ t) (MoveCategory c) _ _ _
pattern LightScreenProtection c b g <- Protection c b g (hasLightScreenOn -> True)
pattern ReflectProtection c b g <- Protection c b g (hasReflectOn -> True)
pattern AuroraVeilProtection c b g <- Protection c b g (hasAuroraVeilOn -> True)
pattern UsedCollisionCourse te <- BS _ (name -> CollisionCourse) _ _ (typeEffect -> te)
pattern UsedElectroDrift te <- BS _ (name -> ElectroDrift) _ _ (typeEffect -> te)
pattern FullHealthProtection a hp maxhp <- BS _ _ (Pokemon _ a _ _ _ (HPVals hp maxhp) _) _ _ 
pattern FluffyCase mvt cnt <- BS _ (Move _ _ mvt _ (makesContact -> cnt)) (AbilityAndType Fluffy _) _ _
pattern PunkRockCase m <- BS _ (mvDetails -> m) (AbilityAndType PunkRock _) _ _
pattern IceScalesCase c <- BS _ (MoveCategory c) (AbilityAndType IceScales _) _ _
pattern AllyHasFriendGuard <- BS _ _ _ (F _ _ _ _ (friendGuardOn -> True)) _
pattern SolidRockCase te <- TargetAbilityTypeEffect SolidRock te
pattern FilterCase te <- TargetAbilityTypeEffect Filter te
pattern PrismArmorCase te <- TargetAbilityTypeEffect PrismArmor te
pattern NeuroForceCase te <- UserAbilityTypeEffect NeuroForce te
pattern TintedLensCase te <- UserAbilityTypeEffect TintedLens te
pattern HoldsExpertBelt te <- UserItemTypeEffect ExpertBelt te
pattern HoldsLifeOrb <- UserItemTypeEffect LifeOrb _

pattern Item a <- Pokemon _ _ (Just a) _ _ _ _
pattern Ability a <- Pokemon _ a _ _ _ _ _
pattern UserAndMove a b <- BS a b _ _ _ 
pattern MoveAndTarget a b <- BS _ a b _ _
pattern MoveType b <- Move _ _ b _ _
pattern MoveCategory b <- Move _ _ _ b _
pattern TypeEffectCalc e <- DC _ e _ _
pattern AbilityAndType a t <- Pokemon _ a _ t _ _ _
pattern AbilityAndStatus a t <- Pokemon _ a _ _ t _ _
pattern CriticalHit a <- DC _ _ _ a
pattern BasepowerAndCategory a b <- Move _ a _ b _
pattern TCount a <- DC _ _ a _
pattern AttackStats a sa <- Pokemon _ _ _ _ _ (Stats _ (SC a _ sa _) _) _
pattern DefenseStats d sd <- Pokemon _ _ _ _ _ (Stats _ (SC _ d _ sd) _) _
pattern SIMove m si <- BS _ (name -> m) (semiInvulnerable . info -> si) _ _
pattern Protection c b g p <- BS _ (MoveCategory c) (info -> p) (F _ _ b _ _) (generation -> g) 
pattern HPVals h m <- Stats (HP h m) _ _
pattern TargetAbilityTypeEffect ab te <- BS _ _ (ability -> ab) _ (typeEffect -> te)
pattern UserAbilityTypeEffect ab te <- BS (ability -> ab) _ _ _ (typeEffect -> te)
pattern UserItemTypeEffect it te <- BS (heldItem -> Just it) _ _ _ (typeEffect -> te)

class TypeSym t where
  isNormalType :: t -> Bool
  isFireType :: t -> Bool
  isWaterType :: t -> Bool
  isRockType :: t -> Bool

data DamageTreeF a =
  Amount Double
  | Multiply a a
  | Add a a
  | UserConsumesGem a
  | TargetConsumesBerry a
  | Randomized [(Double, a)]
  deriving (Eq,Ord,Show,Functor)

-- Formula helpers

amount :: Double -> Free DamageTreeF a
amount = liftF . Amount

multiply :: a -> a -> Free DamageTreeF a
multiply a = liftF . Multiply a

multiplyBasepower :: Double -> BattleState t -> BattleState t
multiplyBasepower m s = s { move = f . move $ s }
  where
    f mv = mv { bp = g . bp $ mv }
    g NoBasepower = NoBasepower
    g OneBasepower = BP m
    g (BP a) = BP $ a * m
    g (MultipliesWithOutItem a b) = MultipliesWithOutItem a $ b * m

anonymizeUserItem, anonymizeUserAbility :: BattleState t -> BattleState t
anonymizeTargetItem, anonymizeTargetAbility :: BattleState t -> BattleState t
anonymizeTargetStatus, anonymizeUserStatus :: BattleState t -> BattleState t
anonymizeUserItem s = s { user = anonymizeItem . user $ s }
anonymizeUserAbility s = s { user = anonymizeAbility . user $ s }
anonymizeTargetItem s = s { target = anonymizeItem . target $ s }
anonymizeTargetAbility s = s { target = anonymizeAbility . target $ s }
anonymizeUserStatus s = s { user = anonymizeStatus . user $ s }
anonymizeTargetStatus s = s { target = anonymizeStatus . target $ s } 

setTargetInfo :: (TargetInfo -> TargetInfo) -> Pokemon a TargetInfo -> Pokemon a TargetInfo
setTargetInfo f p = p { info = f . info $ p }

setStats :: (Stats -> Stats) -> Pokemon a b -> Pokemon a b
setStats f p = p { stats = f . stats $ p}

setAdStats :: (ADStats -> ADStats) -> Pokemon a b -> Pokemon a b
setAdStats f = setStats (\s -> s { adStats = f . adStats $ s}) 

setAdStatChanges :: (ADStatChanges -> ADStatChanges) -> Pokemon a b -> Pokemon a b
setAdStatChanges f = setStats (\s -> s { adStatChanges = f . adStatChanges $ s}) 

removeLightScreen, removeReflect, removeAuroraVeil :: BattleState t -> BattleState t
removeLightScreen s = s { target = setTargetInfo (\i -> i { hasLightScreenOn = False}) . target $ s }
removeReflect s = s { target = setTargetInfo (\i -> i { hasReflectOn = False}) . target $ s }
removeAuroraVeil s = s { target = setTargetInfo (\i -> i { hasAuroraVeilOn = False}) . target $ s }

anonymizeItem, anonymizeAbility, consumeItem, anonymizeStatus :: Pokemon t a -> Pokemon t a
anonymizeItem p = p { heldItem = OtherItem <$ heldItem p }
anonymizeAbility p = p { ability = OtherAbility }
consumeItem p = p { heldItem = Nothing }
anonymizeStatus p = p { volatileStatus = if volatileStatus p == NoStatus then NoStatus else OtherStatus }

removeTargetSemiInvulnerability :: BattleState t -> BattleState t
removeTargetSemiInvulnerability s = s { target = (target s) { info = (info . target $ s) { semiInvulnerable = NoSI}}}

anonymizeMove :: BattleState t -> BattleState t
anonymizeMove s = s {move = (move s) {name = OtherMove}}

level' :: BattleState t -> BattleState t
level' s = let
  lvl = case level . info . user $ s of
    Level' l -> l
    Level l -> l
  in s { user = (user s) { info = (info . user $ s) { level = Level' lvl }}}

targetConsumesBerry :: BattleState t -> BattleState t
targetConsumesBerry s = s { target = consumeItem . target $ s }

randomized :: [(Double, a)] -> Free DamageTreeF a
randomized = liftF . Randomized

isNotHealthy, isBurned :: VolatileStatus -> Bool
isNotHealthy NoStatus = False
isNotHealthy _        = True
isBurned Burned = True
isBurned _      = False

isGenV, isGenVI :: Generation -> Bool
isGenV GenV = True
isGenV _    = True
isGenVI GenVI = True
isGenVI _     = False

-- If user consumed Type Gem, how much the basepower of the move is multiplied
gemMultiplier :: Double
gemMultiplier = 1.5

criticalHitMultiplier :: Generation -> Double
criticalHitMultiplier g = if g <= GenV then 2 else 1.5

makeNeverCriticalHit :: BattleState a -> BattleState a
makeNeverCriticalHit = anonymizeSniper . criticalize
  where
    criticalize x = x { damageCalc = (damageCalc x) { criticalProb = NeverCriticalHit}}
    anonymizeSniper x = x { user = (\u -> if ability u == Sniper then u { ability = OtherAbility} else u) . user $ x}

multiplyAmount :: Double -> a -> Free DamageTreeF a
multiplyAmount d a = do
  b <- amount d
  multiply b a

add :: a -> a -> Free DamageTreeF a
add a b = liftF . Add a $ b

-- Formula

formula :: (Eq t, TypeSym t) => BattleState t -> Free DamageTreeF (BattleState t) 
formula s@(UserHasGem a b) = if a == b 
  then userConsumesGem . multiplyBasepower gemMultiplier $ s 
  else return $ anonymizeUserItem s
  where
    userConsumesGem = liftF . UserConsumesGem . userConsumeItem 
    userConsumeItem x = x { user = consumeItem . user $ x }
formula ZeroDamage = amount 0
formula s@(TypeAdvantageBerry _ (isNormalType -> True) (isNormalType -> True)) = do 
  a <- amount 0.5
  multiply a (targetConsumesBerry s)
formula s@(TypeAdvantageBerry te t u) = if te > 1 && t == u 
  then do 
    a <- amount 0.5
    multiply a $ targetConsumesBerry s 
  else return $ anonymizeTargetItem s
formula s@(CriticalHitCalc p) = randomized [(p, makeAlwaysCriticalHit s), (1-p, makeNeverCriticalHit s)]
  where
    makeAlwaysCriticalHit x = x { damageCalc = (damageCalc x) { criticalProb = AlwaysCriticalHit}}
formula s@UserHasSniper = do 
  a <- amount 1.5
  multiply a $ anonymizeUserAbility s
formula s@(AlwaysCritical g) = do 
  a <- amount (criticalHitMultiplier g)
  multiply a 
    . removeUserNegStatChanges 
    . removeTargetPosStatChanges 
    . removeLightScreen 
    . removeReflect 
    . removeAuroraVeil 
    . makeNeverCriticalHit $ s
    where
      removeUserNegStatChanges b = b { user = setAdStatChanges rmNeg . user $ b}
      removeTargetPosStatChanges b = b { target = setAdStatChanges rmPos . target $ b } 
      rmNeg (SC a d sa sd) = SC (min 1 a) (min 1 d) (min 1 sa) (min 1 sd)
      rmPos (SC a d sa sd) = SC (max 1 a) (max 1 d) (max 1 sa) (max 1 sd)
formula s@(UserHasGuts Physical ThawingOut) = return $ anonymizeUserAbility . anonymizeUserStatus $ s
formula s@(UserHasGuts Physical t) = if isNotHealthy t 
  then return $ multiplyUserAttack 2 . anonymizeUserAbility . anonymizeUserStatus $ s
  else return $ anonymizeUserAbility s
  where
    multiplyUserAttack m b = b { user = setAdStats (\sts -> sts { attack = m * attack sts}) . user $ b}
formula s@(TargetHasMarvelScale Physical t) = 
  if isNotHealthy t then return . multiplyTargetDefense 2 . anonymizeTargetAbility . anonymizeTargetStatus $ s
  else return $ anonymizeTargetAbility s
  where
    multiplyTargetDefense m b = b { target = setAdStats (\sts -> sts { defense = m * defense sts}) . target $ b}
formula s@NeverCritical = do 
  a <- amount (1/50)
  a' <- amount 2
  b <- multiply a (zeroTargets s)
  c <- add a' b
  multiply c (zeroBasepower . removeUserLevel $ s)
  where
    zeroTargets b = b { damageCalc = (damageCalc b) { targetCount = 0}}
    zeroBasepower b = b { move = (move b) { bp = NoBasepower}}
    removeUserLevel b = b { user = (user b ) { info = (info . user $ b) {level = Level 0}}}
formula s@(BasepowerIs b) = multiplyAmount b (setBasepowerOne . multiplyStatChangesAndStats $ s) 
  where
    setBasepowerOne d = d { move = (move d) { bp = OneBasepower }}
    multiplyStatChangesAndStats d = d { 
      user = statChangeMult . user $ d,
      target = statChangeMult . target $ d
      }
    statChangeMult = setStats (\sts -> let
      SC ma md msa msd = adStatChanges sts 
      SC a d sa sd = adStats sts
      in sts { adStats = SC (ma * a) (md * d) (msa * sa) (msd * sd)}
      )
formula s@(Ratio Physical a _ d _) = multiplyAmount (a/d) . level' $ s
formula s@(Ratio Special _ a _ d) = multiplyAmount (a/d) . level' $ s
formula (UserLevel l) = do 
  a2 <- amount 2
  a15 <- amount (1/5)
  am2 <- amount 2
  lvl <- amount l
  b <- multiply a2 lvl
  c <- multiply a15 b
  add am2 c
formula s@ManyTargets = multiplyAmount 0.75 $ setOneTargetOnly s
  where
    setOneTargetOnly b = b { damageCalc = (damageCalc b) { targetCount = 1}}
formula s@(ParentalBondSecond g) = do
  a <- if isGenV g then amount 0.5 else amount 0.25
  multiply a $ anonymizeMove s 
formula s@TargetUsedGlaiveRushPreviousTurn = multiplyAmount 2 $ removeGlaiveRushHistory s
  where
    removeGlaiveRushHistory b = b { target = (target b) { info = (info . target $ b) { usedGlaiveRush = False}}}
formula s@(Weather w t)
  | (isFireType t && isSunny w) || (isWaterType t && isRainy w) = multiplyAmount 1.5 (removeWeather s)
  | (isFireType t && isRainy w) || (isWaterType t && isSunny w) = multiplyAmount 0.5 (removeWeather s)
  where
    removeWeather b = b { field = (field b) { weather = NoWeather }}
formula s@(STAB t (tp:tps) a) = do
  x <- if isAdaptability a then amount 2 else amount 1.5
  if t `elem` (tp:tps) 
  then multiply x (removeUserType s) 
  else return $ removeUserType s 
  where
    removeUserType b = b { user = (user b) { pokemonType = []}}
-- NOTE: This might be moved above the Guts case!
formula s@(UsedFacade t g)
  | isBurned t && isGenVI g = return . anonymizeMove . anonymizeUserStatus $ s
  | isBurned t = multiplyAmount 0.5 (anonymizeMove s) 
  | otherwise = return $ anonymizeMove s
formula s@(UserStatus Burned Physical) = multiplyAmount 0.5 $ anonymizeUserStatus s
formula s@(UsedSurf Underwater) = multiplyAmount 2 $ removeTargetSemiInvulnerability s
formula s@(UsedSurf _) = return $ anonymizeMove s
formula s@(UsedWhirlpool Underwater) = multiplyAmount 2 $ removeTargetSemiInvulnerability s
formula s@(UsedWhirlpool _) = return $ anonymizeMove s
formula s@(UsedEarthquake Underground) = multiplyAmount 2 $ removeTargetSemiInvulnerability s
formula s@(UsedEarthquake _) = return $ anonymizeMove s
formula s@(UsedMagnitude Underground) = multiplyAmount 2 $ removeTargetSemiInvulnerability s
formula s@(UsedMagnitude _) = return $ anonymizeMove s
formula s@(LightScreenProtection Special SingleBattle _) = multiplyAmount 0.5 $ removeLightScreen s
formula s@(LightScreenProtection Special _ g) = multiplyAmount (if isGenV g then 2703/4096 else 2732/4096) $ removeLightScreen s
formula s@(LightScreenProtection _ _ _) = return $ removeLightScreen s
formula s@(ReflectProtection Physical SingleBattle _) = multiplyAmount 0.5 $ removeReflect s
formula s@(ReflectProtection Physical _ g) = multiplyAmount (if isGenV g then 2703/4096 else 2732/4096) $ removeReflect s
formula s@(ReflectProtection _ _ _) = return $ removeReflect s
formula s@(AuroraVeilProtection _ SingleBattle _) = multiplyAmount 0.5 $ removeAuroraVeil s
formula s@(AuroraVeilProtection _ _ g) = multiplyAmount (if isGenV g then 2703/4096 else 2732/4096) $ removeAuroraVeil s
formula s@(UsedCollisionCourse te) = do 
  a <- amount $ 5461/4096
  if te > 1 then multiply a $ anonymizeMove s else return $ anonymizeMove s
formula s@(UsedElectroDrift te) = do
  a <- amount $ 5461/4096
  if te > 1 then multiply a $ anonymizeMove s else return $ anonymizeMove s
formula s@(FullHealthProtection a hp maxhp) = if hp == maxhp && (isMultiScale a || isShadowShield a) 
  then multiplyAmount 0.5 (anonymizeTargetAbility s) else return $ anonymizeTargetAbility s
formula s@(FluffyCase _ MakesContact) = multiplyAmount 0.5 $ makeMoveNonContact s
  where
    makeMoveNonContact b = b { move = (move b) { mvDetails = (mvDetails . move $ b) {makesContact = NoContact }}}
formula s@(FluffyCase t _) = if isFireType t then multiplyAmount 2 $ anonymizeTargetAbility s else return $ anonymizeTargetAbility s
formula s@(PunkRockCase m) = if isSoundBasedMove m then multiplyAmount 0.5 $ anonymizeTargetAbility s 
  else return $ anonymizeTargetAbility s
formula s@(IceScalesCase Special) = multiplyAmount 0.5 $ anonymizeTargetAbility s
formula s@(IceScalesCase _) = return $ anonymizeTargetAbility s
formula s@AllyHasFriendGuard = multiplyAmount 0.5 $ removeTargetAllysFriendGuard s
  where
    removeTargetAllysFriendGuard b = let
      fld = field b
      in b { field = fld { targetAllies = (targetAllies fld) { friendGuardOn = False}}}
formula s@(SolidRockCase te) = superEffCaseModif te 0.75 anonymizeTargetAbility s
formula s@(FilterCase te) = superEffCaseModif te 0.75 anonymizeTargetAbility s
formula s@(PrismArmorCase te) = superEffCaseModif te 0.75 anonymizeTargetAbility s
formula s@(NeuroForceCase te) = superEffCaseModif te 1.25 anonymizeUserAbility s
formula s@(TintedLensCase te) = if te < 1 then multiplyAmount 1.25 $ anonymizeUserAbility s else return $ anonymizeUserAbility s
formula s@(HoldsExpertBelt te) = superEffCaseModif te (4915/4096) anonymizeUserItem s
formula s@HoldsLifeOrb = multiplyAmount (5324/4096) $ anonymizeUserItem s 
formula s@(BS _ (bp -> NoBasepower) _ _ _) = randomized $ do
  x <- map (flip (/) 100 . (+) 85) [0..15]
  return $ (1/16, s { damageCalc = (damageCalc s) { typeEffect = x}})
formula s = amount (typeEffect . damageCalc $ s)

superEffCaseModif :: Double -> Double -> (BattleState t -> BattleState t) -> BattleState t -> Free DamageTreeF (BattleState t)
superEffCaseModif te mult f s = if te > 1 then multiplyAmount mult $ f s else return $ f s
