let cc = (../dhall/package.dhall).countdownConditions

let le = λ(x : Natural) → λ(y : Natural) → Natural/isZero (Natural/subtract y x)

-- f matches (returns "low") for n <= 5; g matches (returns "high") for
-- 3 <= n <= 10. Overlap on [3,5] lets us check that eitherOr prefers f over
-- g there; n > 10 falls in neither, letting us check the all-None case.
let f = λ(n : Natural) → if le n 5 then Some "low" else None Text

let g = λ(n : Natural) → if le 3 n && le n 10 then Some "high" else None Text

let combined = cc.eitherOr f g

in  { onlyFMatches = combined 1
    , overlapPrefersF = combined 4
    , onlyGMatches = combined 7
    , neitherMatches = combined 20
    , -- and the actual production combination, at a threshold each side
      -- individually recognizes: an exact 64-day mark (pow2Days should win)
      -- and a bare power-of-two-seconds mark that isn't day-aligned
      -- (pow2Secs should be the one that answers, via fallback)
      realDaysWins = cc.eitherOr (cc.pow2Days 1) (cc.pow2Secs 1) (64 * 86400)
    , realSecsFallback = cc.eitherOr (cc.pow2Days 1) (cc.pow2Secs 1) 65536
    , realNeitherMatches = cc.eitherOr (cc.pow2Days 1) (cc.pow2Secs 1) 100000
    }
