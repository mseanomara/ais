module Test.AIS.Field.ShipType (tests) where

import AIS.Field.ShipType
import Data.Word
import Test.Tasty
import Test.Tasty.HUnit

-- | Written from Table 51 of ITU-R M.1371-6, not from the decoder
tests :: TestTree
tests = testGroup "ShipType"
  [ testGroup "decodeShipType"
      [ is 0 ShipUnspecified
      , is 5 $ ShipSpecialPurpose BuoyTender
      , is 11 $ ShipSupport FPSO
      , is 24 $ ShipWingInGround $ Carrying HazardOS
      , is 29 $ ShipWingInGround NoAdditionalInfo
      , is 32 ShipLongTow
      , is 37 ShipPleasureCraft
      , is 38 ShipTrawler
      , is 45 $ ShipHighSpeed $ Particular HighSpeedPassengers
      , is 56 $ ShipLocal 56
      , is 59 ShipNeutral
      , is 67 $ ShipPassenger $ Particular Excursion
      , is 70 $ ShipCargo AllOfType
      , is 76 $ ShipCargo $ Particular ContainerShip
      , is 82 $ ShipTanker $ Carrying HazardY
      , is 86 $ ShipTanker $ Particular TugAndBarge
      , is 99 $ ShipOther NoAdditionalInfo
        -- Not in the table
      , is 8 $ ShipReserved 8
      , is 25 $ ShipReserved 25
      , is 68 $ ShipReserved 68
      , is 95 $ ShipReserved 95
      , is 100 $ ShipRegional 100
      , is 199 $ ShipRegional 199
      , is 200 $ ShipReserved 200
      ]
  , testCase "the numbers the table defines are all there are" $
      -- 0, then 8 special purpose, 7 support, 6 wing-in-ground, 10 special
      -- craft, 8 high-speed, 10 more special craft, 9 passenger, 10 cargo,
      -- 8 tanker and 6 other
      length (filter defined [0 .. 255]) @?= 1 + 8 + 7 + 6 + 10 + 8 + 10 + 9 + 10 + 8 + 6
  ]
 where
  is :: Word8 -> ShipType -> TestTree
  is n expected = testCase (show n) $ decodeShipType n @?= expected
  defined n = case decodeShipType n of
    ShipRegional _ -> False
    ShipReserved _ -> False
    _              -> True
