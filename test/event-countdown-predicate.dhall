-- The predicate an ABEventCountdown alert bot would typically be configured
-- with (eitherOr'ing the day- and second-granularity power-of-two checks).
let cc = (../dhall/package.dhall).countdownConditions

in  cc.eitherOr (cc.pow2Days 1) (cc.pow2Secs 1)
