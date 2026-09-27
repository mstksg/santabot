let cc = (../dhall/package.dhall).countdownConditions

in  { pow2Days = cc.pow2Days 1, pow2Secs = cc.pow2Secs 1 }
