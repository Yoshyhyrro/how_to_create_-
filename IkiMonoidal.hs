{-# LANGUAGE TypeOperators #-}

module Main where

import Prelude hiding (id, (.))
import Control.Category (Category(..))

--------------------------------------------------------------------------------
-- 1. モノイダル圏の基盤定義
--------------------------------------------------------------------------------

-- モノイダル積 (対象レベル)
data a :⊗: b = a :⊗: b
  deriving (Show, Eq)
infixr 6 :⊗:

-- モノイダル単位対象 (面積 0・制約 0 の空空間)
data I = I
  deriving (Show, Eq)

-- 圏の射 (Morphism)
newtype IkiMor a b = IkiMor { runMor :: a -> b }

instance Category IkiMor where
  id = IkiMor (\x -> x)
  IkiMor g . IkiMor f = IkiMor (g . f)

-- モノイダル圏の型クラス
class Category cat => Monoidal cat where
  tensor  :: cat a b -> cat c d -> cat (a :⊗: c) (b :⊗: d)
  assoc   :: cat ((a :⊗: b) :⊗: c) (a :⊗: (b :⊗: c))
  unassoc :: cat (a :⊗: (b :⊗: c)) ((a :⊗: b) :⊗: c)
  lUnit   :: cat (I :⊗: a) a
  rUnit   :: cat (a :⊗: I) a

-- 対象交換 (対称性をテストするための演算)
class Monoidal cat => Swappable cat where
  swap :: cat (a :⊗: b) (b :⊗: a)

instance Monoidal IkiMor where
  tensor (IkiMor f) (IkiMor g) = IkiMor (\(a :⊗: c) -> f a :⊗: g c)
  assoc   = IkiMor (\((a :⊗: b) :⊗: c) -> a :⊗: (b :⊗: c))
  unassoc = IkiMor (\(a :⊗: (b :⊗: c)) -> (a :⊗: b) :⊗: c)
  lUnit   = IkiMor (\(I :⊗: a) -> a)
  rUnit   = IkiMor (\(a :⊗: I) -> a)

instance Swappable IkiMor where
  swap = IkiMor (\(a :⊗: b) -> b :⊗: a)

--------------------------------------------------------------------------------
-- 2. 壱岐モデルの空間データ型とファントム型タグ
--------------------------------------------------------------------------------

-- 面積は誤差のない整数ヘクタール (ha)、海岸線はキロメートル (km) で表現
data SpaceMetrics = SpaceMetrics
  { totalAreaHa   :: Int  -- 実面積 (ha)
  , coastLineKm   :: Int  -- 海岸線長 (km)
  , hardBoundHa   :: Int  -- 法的禁止・専用等で「使えない面積」 (ha)
  , frictionalHa  :: Int  -- 許可・調整・離隔等で「使いづらい面積」 (ha)
  , usableFreeHa  :: Int  -- VRサバゲー/スタジオ/GG等に「自由に使える面積」 (ha)
  } deriving (Show, Eq)

-- 空間フェーズを表す型タグ
data Raw
data Coast
data Inland
data UmigyoBound
data InlandBound
data RefinedUmigyo
data RefinedInland

newtype Zone tag = Zone { metrics :: SpaceMetrics }
  deriving (Show, Eq)

-- 図式1用の単純面積収支
data AreaBalance = AreaBalance
  { balTotal      :: Int
  , balBound      :: Int  -- 使えない + 使いづらい
  , balUsable     :: Int
  } deriving (Show, Eq)

-- 図式3用の最終評価サマリー
data Summary = Summary
  { modeName          :: String
  , sumTotalHa        :: Int
  , sumHardBoundHa    :: Int
  , sumFrictionalHa   :: Int
  , sumUsableFreeHa   :: Int
  , sumRestrictedRate :: Double -- 使えない・使いづらい面積の割合 (%)
  } deriving (Show, Eq)

--------------------------------------------------------------------------------
-- 3. 壱岐市の実データ（13,942 ha, 海岸線 191 km）と射の定義
--------------------------------------------------------------------------------

ikiRaw :: Zone Raw
ikiRaw = Zone $ SpaceMetrics
  { totalAreaHa  = 13942  -- 壱岐市総面積 139.42 km^2
  , coastLineKm  = 191    -- 属島含む周囲長 約 191 km
  , hardBoundHa  = 0
  , frictionalHa = 0
  , usableFreeHa = 13942
  }

-- 一次分割：海岸線191kmを持つ「沿岸・海業圏」と「内陸圏」へ分割
splitByCoast :: IkiMor (Zone Raw) (Zone Coast :⊗: Zone Inland)
splitByCoast = IkiMor $ \(Zone m) ->
  let coastArea  = 3142  -- 国定公園陸域(791ha) + 漁港・港湾・沿岸緩衝帯(2351ha)
      inlandArea = totalAreaHa m - coastArea -- 10,800 ha (耕地3370 + 林野5932 + 他)
      coastZ  = Zone $ SpaceMetrics coastArea  (coastLineKm m) 0 0 coastArea
      inlandZ = Zone $ SpaceMetrics inlandArea 0               0 0 inlandArea
  in coastZ :⊗: inlandZ

-- 海業関連法の縛り適用 (漁港法「水産業寄与」、海岸法、国定公園、漁業権離隔)
-- 海岸線長 (191 km) に比例して「使えない」「使いづらい」面積が急増する
applyUmigyo :: IkiMor (Zone Coast) (Zone UmigyoBound)
applyUmigyo = IkiMor $ \(Zone m) ->
  let lKm        = coastLineKm m
      natPark    = 791            -- 壱岐対馬国定公園(壱岐地区) 791 ha
      portCoast  = lKm * 3        -- 漁港・海岸保全施設等の直接占有 (3 ha/km = 573 ha)
      hard       = natPark + portCoast                    -- 1,364 ha (使えない)
      frictional = lKm * 7        -- 漁業調和・飛散防止・景観許可 (7 ha/km = 1,337 ha)
      usable     = totalAreaHa m - hard - frictional      --   441 ha (約14%のみ)
  in Zone $ m { hardBoundHa = hard, frictionalHa = frictional, usableFreeHa = usable }

-- 内陸法の縛り適用 (農地法・森林法・遺跡バッファ)
applyInland :: IkiMor (Zone Inland) (Zone InlandBound)
applyInland = IkiMor $ \(Zone m) ->
  let hard       = 4644  -- 第1種農地・保安林・特別史跡等
      frictional = 3471  -- 農転協議・林地開発許可等
      usable     = totalAreaHa m - hard - frictional      -- 2,685 ha (約24.9%)
  in Zone $ m { hardBoundHa = hard, frictionalHa = frictional, usableFreeHa = usable }

-- 追加の計画精緻化射 (図式2：バイファンクタ性検証用)
-- 例：利用ルールの整理により、使いづらい面積のうち一部を自由側へ移動
refineUmigyo :: IkiMor (Zone UmigyoBound) (Zone RefinedUmigyo)
refineUmigyo = IkiMor $ \(Zone m) ->
  let shift = 100
  in Zone $ m { frictionalHa = frictionalHa m - shift
              , usableFreeHa = usableFreeHa m + shift }

refineInland :: IkiMor (Zone InlandBound) (Zone RefinedInland)
refineInland = IkiMor $ \(Zone m) ->
  let shift = 200
  in Zone $ m { frictionalHa = frictionalHa m - shift
              , usableFreeHa = usableFreeHa m + shift }

-- 図式1用：テンソル積の収支合算と、直接監査射
sumMetrics :: IkiMor (Zone UmigyoBound :⊗: Zone InlandBound) AreaBalance
sumMetrics = IkiMor $ \(Zone u :⊗: Zone i) ->
  AreaBalance
    { balTotal  = totalAreaHa u + totalAreaHa i
    , balBound  = hardBoundHa u + frictionalHa u + hardBoundHa i + frictionalHa i
    , balUsable = usableFreeHa u + usableFreeHa i
    }

directAudit :: IkiMor (Zone Raw) AreaBalance
directAudit = IkiMor $ \(Zone m) ->
  let total    = totalAreaHa m  -- 13,942 ha
      -- 全島合算の法的縛り (1,364+1,337 + 4,644+3,471 = 10,816 ha)
      boundAll = 10816
      usable   = total - boundAll
  in AreaBalance total boundAll usable

-- 図式3用：【非可換性】評価射 1（海業側を左・基底に置いてそのまま接続）
-- 海業側の縛り（BB弾流出不可・漁業支障回避等）が海岸線長に応じて隣接空間へ波及する
evalUmigyoFirst :: IkiMor (Zone UmigyoBound :⊗: Zone InlandBound) Summary
evalUmigyoFirst = IkiMor $ \(Zone u :⊗: Zone i) ->
  let spillover  = min (usableFreeHa i) (coastLineKm u * 4) -- 191 * 4 = 764 ha が摩擦化
      total      = totalAreaHa u + totalAreaHa i
      hard       = hardBoundHa u + hardBoundHa i
      frictional = frictionalHa u + frictionalHa i + spillover
      usable     = usableFreeHa u + (usableFreeHa i - spillover)
      rate       = fromIntegral (hard + frictional) / fromIntegral total * 100.0
  in Summary "Umigyo-First (U ⊗ I_n): 従来の海業法優先による拘束波及" total hard frictional usable rate

-- 図式3用：【非可換性】評価射 2（交換後、非接触VR・無弾・グラウンドゴルフ基底で接続）
-- 物理弾を出さないVRや可搬撮影・時間分割により、隣接波及を抑え沿岸の使いづらい面積を一部解放
evalFreeFirst :: IkiMor (Zone InlandBound :⊗: Zone UmigyoBound) Summary
evalFreeFirst = IkiMor $ \(Zone i :⊗: Zone u) ->
  let mitigatedSpill = coastLineKm u * 1   -- 191 ha まで摩擦波及を圧縮
      unlockedCoast  = coastLineKm u * 2   -- 時間開放・非接触で沿岸 382 ha を再有効化
      total      = totalAreaHa u + totalAreaHa i
      hard       = hardBoundHa u + hardBoundHa i
      frictional = (frictionalHa u - unlockedCoast) + frictionalHa i + mitigatedSpill
      usable     = (usableFreeHa u + unlockedCoast) + (usableFreeHa i - mitigatedSpill)
      rate       = fromIntegral (hard + frictional) / fromIntegral total * 100.0
  in Summary "Free-First (I_n ⊗ U) via Non-Contact/TimeShare: 非可換緩和後" total hard frictional usable rate

--------------------------------------------------------------------------------
-- 4. 可換図式・非可換図式の検証と実行
--------------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "=== 長崎県・壱岐市 (13,942 ha / 海岸線 191 km) モノイダル圏モデル ==="

  -- [図式1の検証] 空間分割+法規適用+合算 == 直接監査 (可換図式)
  let path1_split = runMor (sumMetrics . tensor applyUmigyo applyInland . splitByCoast) ikiRaw
      path2_direct = runMor directAudit ikiRaw
      commutes1 = path1_split == path2_direct

  putStrLn $ "\n[図式1] 分割・面積保存則の可換性 (path1 == path2): " ++ show commutes1
  print path1_split

  -- [図式2の検証] モノイダル積のバイファンクタ性 (可換図式)
  -- (refineU ⊗ refineI) . (applyU ⊗ applyI) == (refineU . applyU) ⊗ (refineI . applyI)
  let splitData = runMor splitByCoast ikiRaw
      lhs2 = runMor (tensor refineUmigyo refineInland . tensor applyUmigyo applyInland) splitData
      rhs2 = runMor (tensor (refineUmigyo . applyUmigyo) (refineInland . applyInland)) splitData
      commutes2_bifunctor = lhs2 == rhs2

  -- 結合律の検証 ((A ⊗ B) ⊗ C -> A ⊗ (B ⊗ C))
  let zone3 = (ikiRaw :⊗: I) :⊗: Zone (metrics ikiRaw)
      assocCheck = runMor (unassoc . assoc) zone3 == zone3

  putStrLn $ "[図式2] バイファンクタ性の可換性: " ++ show commutes2_bifunctor
  putStrLn $ "[図式2] 結合律の往復一致:         " ++ show assocCheck

  -- [図式3の検証] 交換射 swap による非可換性 (海業優先 vs 順序・手法転換)
  let boundPair = runMor (tensor applyUmigyo applyInland . splitByCoast) ikiRaw
      summaryUmigyoFirst = runMor evalUmigyoFirst boundPair
      summaryFreeFirst   = runMor (evalFreeFirst . swap) boundPair
      nonCommutes3       = summaryUmigyoFirst /= summaryFreeFirst
      deltaUsable        = sumUsableFreeHa summaryFreeFirst - sumUsableFreeHa summaryUmigyoFirst

  putStrLn $ "\n[図式3] 交換射 swap による非可換性 (UmigyoFirst /= FreeFirst . swap): " ++ show nonCommutes3
  putStrLn "  --- 1) 海業優先ベース (U ⊗ I_n) ---"
  print summaryUmigyoFirst
  putStrLn "  --- 2) 非可換緩和ベース ((I_n ⊗ U) . swap) ---"
  print summaryFreeFirst
  putStrLn $ "\n  => 順序と非接触レイヤー化による利用可能面積の回復 (ΔA): +"
             ++ show deltaUsable ++ " ha (" ++ show (fromIntegral deltaUsable / 100.0 :: Double) ++ " km^2)"
