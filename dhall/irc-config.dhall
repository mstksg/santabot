{ Type =
    { tick : Double
    , nick : Text
    , password : Optional Text
    , sasl : Bool
    , channels : List Text
    , botConf :
      { name : Text
      , alerts : Text
      , commandBots : List ./types/CommandBot.dhall
      , alertBots : List ./types/AlertBot.dhall
      , phrasebook : List Text
      }
    , server : Text
    , lineBytes : Natural
    }
, default = { password = None Text, sasl = False, lineBytes = 382 }
}
