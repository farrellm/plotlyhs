{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The trendlines of "Graphics.Plotly.Express": ports of plotly.py's
-- @trendline_functions@, with statsmodels' OLS and LOWESS and pandas'
-- window functions, which they call.
module Graphics.Plotly.Internal.Express.Trendline
  ( fitTrendline,
    OlsFit (..),
    olsFit,
    finite,
  )
where

import Control.Monad (forM_, guard, unless, when)
import Control.Monad.ST (runST)
import Data.List (sort)
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (nominalDiffTimeToSeconds)
import Data.Vector.Unboxed qualified as U
import Data.Vector.Unboxed.Mutable qualified as UM
import Graphics.Plotly.Internal.Express.Options

-- | A trendline's y values, one per point with both coordinates, and the
-- header of its hover labels; for points in order of x, each with its x
-- as a number, if it has one, and its y, and whether the x values are
-- times. Nothing if the trendline cannot be fitted (plotly.py raises an
-- error).
fitTrendline :: Trendline -> Bool -> Text -> Text -> [(Maybe Double, Maybe Double)] -> Maybe ([Maybe Double], Text)
fitTrendline t isTime xName yName pts = case t of
  Ols opts -> do
    guard (not (opts.logY && any (maybe False (<= 0)) ys))
    guard (not (opts.logX && any (maybe False (<= 0) . fst) pts))
    let tx = if opts.logX then logBase 10 else id
        ty = if opts.logY then logBase 10 else id
        xl = if opts.logX then "log10(" <> xName <> ")" else xName
        yl = if opts.logY then "log10(" <> yName <> ")" else yName
        both = [(tx x, ty y) | (Just x, Just y) <- pts]
    fit <- olsWith opts.addConstant both
    let out = [Just (if opts.logY then 10 ** v else v) | v <- fit.predicted]
        line = case fit.params of
          [a, b] -> yl <> " = " <> pyG b <> " * " <> xl <> " + " <> pyG a <> "<br>"
          [b]
            | not opts.addConstant -> yl <> " = " <> pyG b <> " * " <> xl <> "<br>"
            | otherwise -> yl <> " = " <> pyG b <> "<br>"
          _ -> ""
    pure (out, "<b>OLS trendline</b><br>" <> line <> "R<sup>2</sup>=" <> pyF fit.rSquared <> "<br><br>")
  Lowess frac
    | frac < 0 || frac > 1 -> Nothing
    | otherwise ->
        let both = [(x, y) | (Just x, Just y) <- pts]
            usable = [(x, y) | (x, y) <- both, finite x, finite y]
            fitted = lowess frac (map fst usable) (map snd usable)
            -- One value per point with both coordinates, as the trace's x
            -- has: none at points with an x or y that is not finite.
            align [] _ = []
            align ((x, y) : more) fs
              | finite x && finite y, f : fs' <- fs = Just f : align more fs'
              | otherwise = Nothing : align more fs
         in Just (align both fitted, "<b>LOWESS trendline</b><br><br>")
  Rolling _ agg | badAggregate agg -> Nothing
  Expanding _ agg | badAggregate agg -> Nothing
  Rolling opts agg -> do
    vals <- case opts.window of
      Rows n -> rows n False (fromMaybe n opts.minPeriods) agg
      CenteredRows n -> rows n True (fromMaybe n opts.minPeriods) agg
      Within d
        | isTime, all (isJust . fst) pts -> Just (spanWindows (realToFrac (nominalDiffTimeToSeconds d)) (fromMaybe 1 opts.minPeriods) agg)
        | otherwise -> Nothing
    pure (keep vals, header "Rolling" (aggName agg))
  Expanding minp agg ->
    pure (keep (windowed minp agg yv [(0, i + 1) | i <- [0 .. U.length yv - 1]]), header "Expanding" (aggName agg))
  Ewm opts _ | badDecay opts.decay -> Nothing
  Ewm opts agg ->
    let com = comOf opts.decay
        out = case agg of
          EwmMean -> ewmMean com opts ys
          EwmVar -> ewmVar com opts ys
          EwmStd -> map (fmap (sqrt . max 0)) (ewmVar com opts ys)
     in Just (keep out, header "Exponentially Weighted" (case agg of EwmMean -> "mean"; EwmStd -> "std"; EwmVar -> "var"))
  where
    ys = map snd pts
    -- The y values, NaN for none, as pandas has them.
    yv = U.fromList (map (fromMaybe nan) ys)
    -- The values at points with both coordinates.
    keep vals = [v | ((Just _, Just _), v) <- zip pts vals]
    header mode f = "<b>" <> mode <> " " <> f <> " trendline</b><br><br>"
    rows n centered minp agg
      | n < 1 || minp < 0 || minp > n = Nothing
      | otherwise =
          let total = U.length yv
              off = if centered then (n - 1) `div` 2 else 0
           in Just (windowed minp agg yv [(max 0 (i + 1 + off - n), min total (i + 1 + off)) | i <- [0 .. total - 1]])
    -- The points with x within d before each one, as x is in order: the
    -- window's start only moves forward.
    spanWindows d minp agg =
      let xs = U.fromList [x | (Just x, _) <- pts]
          start lo i = until (\j -> j > i || xs U.! j > xs U.! i - d) (+ 1) lo
          starts = drop 1 (scanl start 0 [0 .. U.length xs - 1])
       in windowed minp agg yv [(s, max s (i + 1)) | (i, s) <- zip [0 ..] starts]

finite :: Double -> Bool
finite v = not (isNaN v || isInfinite v)

-- | An aggregate pandas refuses: a quantile outside 0 to 1.
badAggregate :: Aggregate -> Bool
badAggregate = \case
  Quantile q -> not (q >= 0 && q <= 1)
  _ -> False

-- | A decay pandas refuses: a negative centre of mass, a span below 1, a
-- half-life not above 0, or a smoothing factor outside (0, 1]; or NaN.
badDecay :: Decay -> Bool
badDecay = \case
  CenterOfMass c -> isNaN c || c < 0
  DecaySpan s -> isNaN s || s < 1
  HalfLife h -> isNaN h || h <= 0
  Alpha a -> not (a > 0 && a <= 1)

-- | pandas' name for an aggregate.
aggName :: Aggregate -> Text
aggName = \case
  Mean -> "mean"
  Sum -> "sum"
  Median -> "median"
  Minimum -> "min"
  Maximum -> "max"
  Std _ -> "std"
  Var _ -> "var"
  Quantile _ -> "quantile"

-- * Windows

-- | An aggregate of each window of values (NaN for none), from index s up
-- to e, if it has at least @minp@ values (and for all but a sum, at least
-- one), as pandas' @roll_*@ functions compute them. Windows only move
-- forward, so each updates the last one's state when they overlap.
windowed :: Int -> Aggregate -> U.Vector Double -> [(Int, Int)] -> [Maybe Double]
windowed minp agg vals bounds = case agg of
  Sum -> map sumOf (slide sumAcc)
  Mean -> map meanOf (slide sumAcc)
  Var ddof -> map (varOf ddof) (slide varAcc)
  -- As pandas' zsqrt: a variance rounded below 0 is 0.
  Std ddof -> map (fmap (\v -> if v < 0 then 0 else sqrt v) . varOf ddof) (slide varAcc)
  Median -> map (ordered (\st -> let h = st.count `div` 2 in if odd st.count then nth st h else (nth st (h - 1) + nth st h) / 2)) (slide orderAcc)
  Minimum -> map (ordered (`nth` 0)) (slide orderAcc)
  Maximum -> map (ordered (\st -> nth st (st.count - 1))) (slide orderAcc)
  Quantile q ->
    map
      ( ordered $ \st ->
          let idx = q * fromIntegral (st.count - 1)
              lo = floor idx :: Int
           in if idx == fromIntegral lo then nth st lo else nth st lo + (nth st (lo + 1) - nth st lo) * (idx - fromIntegral lo)
      )
      (slide orderAcc)
  where
    slide :: Acc s -> [s]
    slide acc = slideWindows acc vals bounds
    enough nobs = nobs >= max 1 minp
    -- pandas' calc_sum, with the sum of a run of one value exact.
    sumOf :: SumState -> Maybe Double
    sumOf st
      | st.count == 0 && minp <= 0 = Just 0
      | st.count >= minp = Just (if st.same >= st.count then st.prev * fromIntegral st.count else st.total)
      | otherwise = Nothing
    -- pandas' calc_mean, keeping the sign of values of one sign.
    meanOf :: SumState -> Maybe Double
    meanOf st
      | enough st.count =
          let r = st.total / fromIntegral st.count
           in Just
                ( if
                    | st.same >= st.count -> st.prev
                    | st.negatives == 0 && r < 0 -> 0
                    | st.negatives == st.count && r > 0 -> 0
                    | otherwise -> r
                )
      | otherwise = Nothing
    -- pandas' calc_var: 0 for one value, or a run of equal ones.
    varOf :: Int -> VarState -> Maybe Double
    varOf ddof st
      | st.n >= fromIntegral (max 1 minp) && st.n > fromIntegral ddof =
          Just (if st.n == 1 || fromIntegral st.same >= st.n then 0 else st.squares / (st.n - fromIntegral ddof))
      | otherwise = Nothing
    ordered :: (OrderState -> Double) -> OrderState -> Maybe Double
    ordered f st = if enough st.count then Just (f st) else Nothing
    nth st i = fst (Set.elemAt i st.values)

-- | How a window's state changes as values, by their index, enter and
-- leave it.
data Acc s = Acc
  { -- | The state of an empty window, from its first value.
    fresh :: Double -> s,
    enter :: Int -> Double -> s -> s,
    leave :: Int -> Double -> s -> s,
    -- | Whether the state has lost too much precision to update, and is
    -- computed again from the window's values.
    unstable :: s -> Bool,
    -- | The state, so computed.
    settle :: s -> s
  }

-- | The state of each window, as pandas' @roll_*@ functions walk windows
-- that only move forward: from the last window's state, by values leaving
-- and then entering, unless the two do not overlap.
slideWindows :: Acc s -> U.Vector Double -> [(Int, Int)] -> [s]
slideWindows acc vals = go Nothing
  where
    at j = vals U.! j
    from s e = acc.settle (List.foldl' (\st j -> acc.enter j (at j) st) (acc.fresh (if s < U.length vals then at s else nan)) [s .. e - 1])
    go _ [] = []
    go prev ((s, e) : more) =
      let st = case prev of
            Just (s0, e0, st0)
              | s < e0 ->
                  let left = List.foldl' (\x j -> acc.leave j (at j) x) st0 [s0 .. s - 1]
                      entered = List.foldl' (\x j -> acc.enter j (at j) x) left [e0 .. e - 1]
                   in if acc.unstable entered then from s e else entered
            _ -> from s e
       in st : go (Just (s, e, st)) more

-- | A running sum, as pandas' add_sum and add_mean keep it: Kahan
-- summation, with errors apart for values entering and leaving; the
-- count of negative values; and the run of equal values last entered.
data SumState = SumState
  { count :: !Int,
    total :: !Double,
    negatives :: !Int,
    enterError :: !Double,
    leaveError :: !Double,
    same :: !Int,
    prev :: !Double
  }

sumAcc :: Acc SumState
sumAcc = Acc {fresh = SumState 0 0 0 0 0 0, enter, leave, unstable = const False, settle = id}
  where
    enter _ v st
      | isNaN v = st
      | otherwise =
          let y = v - st.enterError
              t = st.total + y
           in st
                { count = st.count + 1,
                  total = t,
                  enterError = t - st.total - y,
                  negatives = st.negatives + signBit v,
                  same = if v == st.prev then st.same + 1 else 1,
                  prev = v
                }
    leave _ v st
      | isNaN v = st
      | otherwise =
          let y = -v - st.leaveError
              t = st.total + y
           in st {count = st.count - 1, total = t, leaveError = t - st.total - y, negatives = st.negatives - signBit v}
    signBit v = if v < 0 || isNegativeZero v then 1 else 0

-- | A running variance, as pandas' add_var and remove_var keep it:
-- Welford's method, with Kahan summation of the mean; and the run of
-- equal values last entered.
data VarState = VarState
  { n :: !Double,
    mean :: !Double,
    squares :: !Double,
    enterError :: !Double,
    leaveError :: !Double,
    lostPrecision :: !Bool,
    same :: !Int,
    prev :: !Double
  }

varAcc :: Acc VarState
varAcc =
  Acc
    { fresh = VarState 0 0 0 0 0 False 0,
      enter,
      leave,
      unstable = (.lostPrecision),
      settle = \st -> st {lostPrecision = False}
    }
  where
    enter _ v st
      | isNaN v = st
      | otherwise =
          let n' = st.n + 1
              prevMean = st.mean - st.enterError
              y = v - st.enterError
              t = y - st.mean
              mean' = st.mean + t / n'
              squares' = st.squares + (v - prevMean) * (v - mean')
           in VarState n' mean' squares' (t + st.mean - y) st.leaveError (st.lostPrecision || cancelled st.squares squares') (if v == st.prev then st.same + 1 else 1) v
    leave _ v st
      | isNaN v = st
      | st.n - 1 == 0 = st {n = 0, mean = 0, squares = 0, lostPrecision = False}
      | otherwise =
          let n' = st.n - 1
              prevMean = st.mean - st.leaveError
              y = v - st.leaveError
              t = y - st.mean
              mean' = st.mean - t / n'
              squares' = st.squares - (v - prevMean) * (v - mean')
           in VarState n' mean' squares' st.enterError (t + st.mean - y) (st.lostPrecision || cancelled st.squares squares') st.same st.prev
    -- Fewer than about 3 significant digits left, as pandas' InvCondTol.
    cancelled before after = before * (2.220446049250313e-16 * 1e3) > after

-- | The values of a window in order, each with its index to keep equal
-- values apart, as pandas' skiplist has them.
data OrderState = OrderState {count :: !Int, values :: !(Set (Double, Int))}

orderAcc :: Acc OrderState
orderAcc = Acc {fresh = const (OrderState 0 Set.empty), enter, leave, unstable = const False, settle = id}
  where
    enter j v st
      | isNaN v = st
      | otherwise = OrderState (st.count + 1) (Set.insert (v, j) st.values)
    leave j v st
      | isNaN v = st
      | otherwise = OrderState (st.count - 1) (Set.delete (v, j) st.values)

nan :: Double
nan = 0 / 0

-- | The middle value, or the mean of the middle two.
median :: [Double] -> Double
median vs =
  let s = U.fromList (sort vs)
      h = U.length s `div` 2
   in if odd (U.length s) then s U.! h else (s U.! (h - 1) + s U.! h) / 2

-- | pandas' centre of mass for a decay.
comOf :: Decay -> Double
comOf = \case
  CenterOfMass c -> c
  DecaySpan s -> (s - 1) / 2
  HalfLife h -> 1 / (1 - exp (log 0.5 / h)) - 1
  Alpha a -> (1 - a) / a

-- | pandas' exponentially weighted mean.
ewmMean :: Double -> EwmOptions -> [Maybe Double] -> [Maybe Double]
ewmMean _ _ [] = []
ewmMean com opts (y0 : rest) = out0 : go (fromEnum (isJust y0)) y0 1 rest
  where
    minp = max 1 opts.minPeriods
    alpha = 1 / (1 + com)
    oldFactor = 1 - alpha
    newWt = if opts.adjust then 1 else alpha
    out0 = if fromEnum (isJust y0) >= minp then y0 else Nothing
    go _ _ _ [] = []
    go nobs weighted oldWt (cur : more) =
      let nobs' = nobs + fromEnum (isJust cur)
          (weighted', oldWt') = case weighted of
            Just w
              | isJust cur || not opts.ignoreNa ->
                  let ow = oldWt * oldFactor
                   in case cur of
                        Just c ->
                          ( Just (if w /= c then (ow * w + newWt * c) / (ow + newWt) else w),
                            if opts.adjust then ow + newWt else 1
                          )
                        Nothing -> (weighted, ow)
              | otherwise -> (weighted, oldWt)
            Nothing -> (cur, oldWt)
       in (if nobs' >= minp then weighted' else Nothing) : go nobs' weighted' oldWt' more

-- | pandas' exponentially weighted variance, without bias.
ewmVar :: Double -> EwmOptions -> [Maybe Double] -> [Maybe Double]
ewmVar _ _ [] = []
ewmVar com opts (y0 : rest) = Nothing : go (fromEnum (isJust y0)) y0 0 1 1 1 rest
  where
    minp = max 1 opts.minPeriods
    alpha = 1 / (1 + com)
    oldFactor = 1 - alpha
    newWt = if opts.adjust then 1 else alpha
    go _ _ _ _ _ _ [] = []
    go nobs mean cov sumWt sumWt2 oldWt (cur : more) =
      let nobs' = nobs + fromEnum (isJust cur)
          (mean', cov', sumWt', sumWt2', oldWt') = case mean of
            Just m
              | isJust cur || not opts.ignoreNa ->
                  let sw = sumWt * oldFactor
                      sw2 = sumWt2 * oldFactor * oldFactor
                      ow = oldWt * oldFactor
                   in case cur of
                        Just c ->
                          let m' = if m /= c then (ow * m + newWt * c) / (ow + newWt) else m
                              cv = (ow * (cov + (m - m') * (m - m')) + newWt * ((c - m') * (c - m'))) / (ow + newWt)
                              sw' = sw + newWt
                              sw2' = sw2 + newWt * newWt
                              ow' = ow + newWt
                           in if opts.adjust
                                then (Just m', cv, sw', sw2', ow')
                                else (Just m', cv, sw' / ow', sw2' / (ow' * ow'), 1)
                        Nothing -> (mean, cov, sw, sw2, ow)
              | otherwise -> (mean, cov, sumWt, sumWt2, oldWt)
            Nothing -> (cur, cov, sumWt, sumWt2, oldWt)
          value
            | nobs' >= minp =
                let numerator = sumWt' * sumWt'
                    denominator = numerator - sumWt2'
                 in if denominator > 0 then Just (numerator / denominator * cov') else Nothing
            | otherwise = Nothing
       in value : go nobs' mean' cov' sumWt' sumWt2' oldWt' more

-- | An OLS fit: its parameters (the intercept first, if fitted), its
-- values at the points, and R².
data OlsFit = OlsFit
  { params :: [Double],
    predicted :: [Double],
    rSquared :: Double
  }
  deriving stock (Eq, Show)

-- | The OLS fit of y to x, with an intercept, as plotly.py's default
-- @"ols"@ trendline; Nothing for fewer than two points.
olsFit :: [(Double, Double)] -> Maybe OlsFit
olsFit = olsWith True

-- | statsmodels' OLS of y on x, with a constant added unless x is one
-- already, as @add_constant@ does.
olsWith :: Bool -> [(Double, Double)] -> Maybe OlsFit
olsWith withConstant pts
  | length pts < 2 = Nothing
  | (x0 : _) <- xs,
    all (== x0) xs,
    x0 /= 0 =
      -- x is the constant: y is fitted by its mean.
      let b = sum [x * y | (x, y) <- pts] / sum [x * x | (x, _) <- pts]
       in Just (fitted [b] (map (\(x, _) -> b * x) pts) True)
  | withConstant =
      let mx = sum xs / n
          my = sum ys / n
          sxx = sum [(x - mx) ^ (2 :: Int) | x <- xs]
          b = if sxx == 0 then 0 else sum [(x - mx) * (y - my) | (x, y) <- pts] / sxx
          a = my - b * mx
       in Just (fitted [a, b] [a + x * b | x <- xs] True)
  | otherwise =
      let sxx = sum [x * x | x <- xs]
          b = if sxx == 0 then 0 else sum [x * y | (x, y) <- pts] / sxx
       in Just (fitted [b] [x * b | x <- xs] False)
  where
    xs = map fst pts
    ys = map snd pts
    n = fromIntegral (length pts)
    fitted ps predictions centred =
      let ssr = sum [(y - p) ^ (2 :: Int) | (y, p) <- zip ys predictions]
          my = sum ys / n
          tss = if centred then sum [(y - my) ^ (2 :: Int) | y <- ys] else sum [y * y | y <- ys]
       in OlsFit ps predictions (1 - ssr / tss)

-- | statsmodels' LOWESS, robustified three times, of points in order of
-- x: the smoothed y at each point.
lowess :: Double -> [Double] -> [Double] -> [Double]
lowess frac xl yl = U.toList (iterate (fit . rw) (fit (U.replicate n 1)) !! 3)
  where
    xv = U.fromList xl
    yv = U.fromList yl
    n = U.length xv
    k = min n (max 2 (floor (frac * fromIntegral n + 1e-10)))
    -- Bisquare weights of the residuals, scaled by 6 times their median.
    rw yfit =
      let res = U.zipWith (\y f -> abs (y - f)) yv yfit
          med = median (U.toList res)
          scaled = if med == 0 then U.map (\r -> if r > 0 then 1 else 0) res else U.map (/ (6 * med)) res
       in U.map (\s -> let t = min 1 s in (1 - t * t) * (1 - t * t)) scaled
    -- One pass: the fit at every point, from residual weights.
    fit :: U.Vector Double -> U.Vector Double
    fit weights = runST $ do
      yfit <- UM.replicate n 0
      let loop i lastFit leftEnd rightEnd = do
            let xval = xv U.! i
                (le, re) = neighbourhood xval leftEnd rightEnd
                radius = max (xval - xv U.! le) (xv U.! (re - 1) - xval)
                js = [le .. re - 1]
                ws =
                  [ if radius > 0 then let d = abs (xv U.! j - xval) / radius; c = 1 - d * d * d in c * c * c * weights U.! j else 0 / 0
                  | j <- js
                  ]
                total = sum ws
                value
                  | length (filter (> 1e-12) ws) < 2 = yv U.! i
                  | otherwise =
                      let wn = map (/ total) ws
                          sx = List.foldl' (+) 0 [w * xv U.! j | (w, j) <- zip wn js]
                          sd = max 1e-12 (List.foldl' (+) 0 [w * (xv U.! j - sx) ^ (2 :: Int) | (w, j) <- zip wn js])
                       in List.foldl' (+) 0 [w * (1 + (xval - sx) * (xv U.! j - sx) / sd) * yv U.! j | (w, j) <- zip wn js]
            UM.write yfit i value
            -- Points skipped since the last fit are interpolated.
            when (lastFit < i - 1) $ do
              fi <- UM.read yfit i
              fl <- UM.read yfit lastFit
              let denom = xval - xv U.! lastFit
              forM_ [lastFit + 1 .. i - 1] $ \j -> do
                let a = (xv U.! j - xv U.! lastFit) / denom
                UM.write yfit j (a * fi + (1 - a) * fl)
            -- Points at the same x take this fit.
            let ties lf j
                  | j >= n = pure (lf, n - 1)
                  | xv U.! j > xv U.! lf = pure (lf, j)
                  | otherwise = UM.read yfit lf >>= UM.write yfit j >> ties j (j + 1)
            (lastFit', kEnd) <- ties i (i + 1)
            unless (lastFit' >= n - 1) $ loop (max (kEnd - 1) (lastFit' + 1)) lastFit' le re
      when (n > 0) (loop 0 (-1) 0 k)
      U.freeze yfit
    neighbourhood xval le re
      | re < n && xval > (xv U.! le + xv U.! re) / 2 = neighbourhood xval (le + 1) (re + 1)
      | otherwise = (le, re)

-- | A number as Python's @%g@ writes it: six significant digits.
pyG :: Double -> Text
pyG v
  | isNaN v = "nan"
  | isInfinite v = if v > 0 then "inf" else "-inf"
  | v == 0 = if isNegativeZero v then "-0" else "0"
  | otherwise = sign <> body
  where
    sign = if v < 0 then "-" else ""
    r = toRational (abs v)
    e0 = until (\k -> 10 ^^ (k + 1) > r) (+ 1) (until (\k -> 10 ^^ k <= r) (subtract 1) 0) :: Int
    n0 = round (r * 10 ^^ (5 - e0)) :: Integer
    (n, e) = if n0 >= 1000000 then (n0 `div` 10, e0 + 1) else (n0, e0)
    digits = T.pack (show n)
    body
      | e >= -4 && e < 6 =
          let decimals = 5 - e
              padded = T.replicate (decimals + 1 - T.length digits) "0" <> digits
              (whole, frac) = T.splitAt (T.length padded - decimals) padded
           in stripZeros whole frac
      | otherwise =
          let (m1, mrest) = T.splitAt 1 digits
           in stripZeros m1 mrest <> "e" <> (if e < 0 then "-" else "+") <> T.justifyRight 2 '0' (T.pack (show (abs e)))
    stripZeros whole frac = case T.dropWhileEnd (== '0') frac of
      "" -> whole
      f -> whole <> "." <> f

-- | A number as Python's @%f@ writes it: six decimals.
pyF :: Double -> Text
pyF v
  | isNaN v = "nan"
  | isInfinite v = if v > 0 then "inf" else "-inf"
  | otherwise =
      let n = round (toRational (abs v) * 1000000) :: Integer
          (whole, frac) = n `divMod` 1000000
       in (if v < 0 || isNegativeZero v then "-" else "") <> T.pack (show whole) <> "." <> T.justifyRight 6 '0' (T.pack (show frac))
