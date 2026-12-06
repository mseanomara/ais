-- | Test vectors
--
-- Every vector is a real sentence, with the payload and fill bits it carries
-- written out. There are no made up ones: a vector built from the field tables
-- would only show that the decoder agrees with whoever read the tables.
--
-- Where the expected values of a vector come from is said in the tests that
-- use it. Published sentences were taken from:
--
--   * gpsd test/sample.aivdm
--     (https://grok.dragonflybsd.org/source/xref/dports/astro/gpsd/gpsd-3.20/test/sample.aivdm)
--   * gpsd "AIVDM/AIVDO protocol decoding" (https://gpsd.gitlab.io/gpsd/AIVDM.html)
--   * pyais README and docs (https://pypi.org/project/pyais/)
--   * the rs162 crate type 21 tests (https://docs.rs/crate/rs162/0.1.4/source/src/decode/ais/type21.rs)
--
-- Every real sentence was checked against its NMEA checksum.
module AIS.Test.Vectors where

import Data.ByteString (ByteString)

-- | An armored payload as a decoder receives it
data Vector = Vector
  { sentences :: [ByteString]
    -- ^ The sentences it came from
  , armored   :: ByteString
  , fill      :: Int
    -- ^ Fill bits of the last fragment.
  }

--------------------------------------------------------------------------------
-- Real
--------------------------------------------------------------------------------

-- | Reference point DFO2, message 21 in two fragments (rs162 tests)
dfo2 :: Vector
dfo2 = Vector
  { sentences = [dfo2a, dfo2b]
  , armored = "E4eHJhPR37q0000000000000000KUOSc=rq4h00000a@20"
  , fill    = 4
  }

dfo2a, dfo2b :: ByteString
dfo2a = "!AIVDM,2,1,7,B,E4eHJhPR37q0000000000000000KUOSc=rq4h00000a,0*4A"
dfo2b = "!AIVDM,2,2,7,B,@20,4*54"

-- | Message 21 with a name extension, in two fragments (gpsd sample.aivdm)
greene :: Vector
greene = Vector
  { sentences = [greeneA, greeneB]
  , armored = "E1mg=5J1T4W0h97aRh6ba84<h2d;W:Te=eLvH50```q:D44QDlp0C1DU00"
  , fill    = 2
  }

greeneA, greeneB :: ByteString
greeneA = "!AIVDM,2,1,5,B,E1mg=5J1T4W0h97aRh6ba84<h2d;W:Te=eLvH50```q,0*46"
greeneB = "!AIVDM,2,2,5,B,:D44QDlp0C1DU00,2*36"

-- | Message 1, turning left fast (Schwehr sample, gpsd sample.aivdm)
schwehr1 :: Vector
schwehr1 = Vector
  { sentences = [schwehr1Line]
  , armored   = "15RTgt0PAso;90TKcjM8h6g208CQ"
  , fill      = 0
  }

schwehr1Line :: ByteString
schwehr1Line = "!AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ,0*4A"

-- | Message 1, moored (gpsd documentation example)
gpsdDoc1 :: Vector
gpsdDoc1 = Vector
  { sentences = ["!AIVDM,1,1,,B,177KQJ5000G?tO`K>RA1wUbN0TKH,0*5C"]
  , armored   = "177KQJ5000G?tO`K>RA1wUbN0TKH"
  , fill      = 0
  }

-- | Message 1, rate of turn and heading not available (pyais README)
pyais1 :: Vector
pyais1 = Vector
  { sentences = ["!AIVDM,1,1,,B,15NG6V0P01G?cFhE`R2IU?wn28R>,0*05"]
  , armored   = "15NG6V0P01G?cFhE`R2IU?wn28R>"
  , fill      = 0
  }

-- | Message 2, turning right fast (gpsd sample.aivdm)
sample2 :: Vector
sample2 = Vector
  { sentences = ["!AIVDM,1,1,,B,25Cjtd0Oj;Jp7ilG7=UkKBoB0<06,0*60"]
  , armored   = "25Cjtd0Oj;Jp7ilG7=UkKBoB0<06"
  , fill      = 0
  }

-- | Message 3 (Schwehr sample, gpsd sample.aivdm)
schwehr3 :: Vector
schwehr3 = Vector
  { sentences = ["!AIVDM,1,1,,A,38Id705000rRVJhE7cl9n;160000,0*40"]
  , armored   = "38Id705000rRVJhE7cl9n;160000"
  , fill      = 0
  }

-- | Message 8, own DAC 366 (pyais docs)
pyais8 :: Vector
pyais8 = Vector
  { sentences = ["!AIVDM,1,1,,A,85Mwp`1Kf3aCnsNvBWLi=wQuNhA5t43N`5nCuI=p<IBfVqnMgPGs,0*47"]
  , armored   = "85Mwp`1Kf3aCnsNvBWLi=wQuNhA5t43N`5nCuI=p<IBfVqnMgPGs"
  , fill      = 0
  }

-- | Message 8 from own ship, an @!AIVDO@ sentence (gpsd sample.aivdm)
own8 :: Vector
own8 = Vector
  { sentences = [own8Line]
  , armored   = "8>jR06@0Bk3:wOli;<`WPhh<1rqVBQf2V@Pdt0J82avIM2b<<Rv1t<ot=@1"
  , fill      = 2
  }

own8Line :: ByteString
own8Line = "!AIVDO,1,1,4,B,8>jR06@0Bk3:wOli;<`WPhh<1rqVBQf2V@Pdt0J82avIM2b<<Rv1t<ot=@1,2*54"

-- | Message 6 (gpsd sample.aivdm)
sample6 :: Vector
sample6 = Vector
  { sentences = ["!AIVDM,1,1,,B,6B?n;be:cbapalgc;i6?Ow4,2*4A"]
  , armored   = "6B?n;be:cbapalgc;i6?Ow4"
  , fill      = 2
  }

-- | Message 5 in two fragments (gpsd documentation example)
mtMitchell :: Vector
mtMitchell = Vector
  { sentences =
      [ "!AIVDM,2,1,3,B,55P5TL01VIaAL@7WKO@mBplU@<PDhh000000001S;AJ::4A80?4i@E53,0*3E"
      , "!AIVDM,2,2,3,B,1@0000000000000,2*55"
      ]
  , armored   = "55P5TL01VIaAL@7WKO@mBplU@<PDhh000000001S;AJ::4A80?4i@E531@0000000000000"
  , fill      = 2
  }

-- | Every published vector
real :: [Vector]
real = [dfo2, greene, schwehr1, gpsdDoc1, pyais1, sample2, schwehr3, pyais8, own8, sample6, mtMitchell]

--------------------------------------------------------------------------------
-- Captured
--------------------------------------------------------------------------------

-- Received with an RTL-SDR and rtl_ais in Newport Beach, California, on
-- 2026-12-06 in the evening, at about 02:38 UTC the next day.
-- They are real, but nothing independent says what they should decode to.
-- The expected values in the tests are the decoder's own, and each was checked
-- by hand against something else: a position in the harbor or a base station,
-- a name against its call sign, and so on.

-- | Message 18 from 338550819, a Class B unit in Newport Harbor
capClassB :: Vector
capClassB = Vector
  { sentences = ["!AIVDM,1,1,,A,B52oP8h00=q2b>TkkGfWkwd5WP06,0*40"]
  , armored   = "B52oP8h00=q2b>TkkGfWkwd5WP06"
  , fill      = 0
  }

-- | Message 4 from 3669139, a base station with a GPS week rollover error
capBase :: Vector
capBase = Vector
  { sentences = ["!AIVDM,1,1,,A,403OtTiuM;RVaoQsd0C6IDg020S:,0*2C"]
  , armored   = "403OtTiuM;RVaoQsd0C6IDg020S:"
  , fill      = 0
  }

-- | Message 5 from 367678390, EL TIGRE, in two fragments
capElTigre :: Vector
capElTigre = Vector
  { sentences = 
      [ "!AIVDM,2,1,2,A,55NaCeP00001L@W;CK4Dj1@TM8F22222222222001H;3365@D53QEl3l,0*4D"
      , "!AIVDM,2,2,2,A,U80Q@@j80hH8880,2*50"
      ]
  , armored   = "55NaCeP00001L@W;CK4Dj1@TM8F22222222222001H;3365@D53QEl3lU80Q@@j80hH8880"
  , fill      = 2
  }

-- | Message 24 part A from 338223624, REEL ENERGY
capReelEnergyA :: Vector
capReelEnergyA = Vector
  { sentences = ["!AIVDM,1,1,,A,H52SR218DDj0DpE8MT000000000,0*69"]
  , armored   = "H52SR218DDj0DpE8MT000000000"
  , fill      = 0
  }

-- | Message 24 part B from 338223624, REEL ENERGY, without call sign
capReelEnergyB :: Vector
capReelEnergyB = Vector
  { sentences = ["!AIVDM,1,1,,A,H52SR24U71B=9>000000001@4330,0*30"]
  , armored   = "H52SR24U71B=9>000000001@4330"
  , fill      = 0
  }

-- | Message 24 part B from 368246220, AVONTUUR
capAvontuurStatic :: Vector
capAvontuurStatic = Vector
  { sentences = ["!AIVDM,1,1,,A,H5O;uk4U653<HTSG4=poni0hE33t,0*2C"]
  , armored   = "H5O;uk4U653<HTSG4=poni0hE33t"
  , fill      = 0
  }

-- | Message 24 part A from 368246220, AVONTUUR
capAvontuurA :: Vector
capAvontuurA = Vector
  { sentences = ["!AIVDM,1,1,,A,H5O;uk05HtqAEE:222222222220,0*00"]
  , armored   = "H5O;uk05HtqAEE:222222222220"
  , fill      = 0
  }

-- | Message 18 from 368246220, AVONTUUR, 34 seconds past
capAvontuurPos1 :: Vector
capAvontuurPos1 = Vector
  { sentences = ["!AIVDM,1,1,,A,B5O;uk0005q2hhTkfI9wLEi1VDu:,0*2F"]
  , armored   = "B5O;uk0005q2hhTkfI9wLEi1VDu:"
  , fill      = 0
  }

-- | Message 18 from 368246220, AVONTUUR, a second later
capAvontuurPos2 :: Vector
capAvontuurPos2 = Vector
  { sentences = ["!AIVDM,1,1,,B,B5O;uk0005q2hiTkfH5wLEiQVDkr,0*16"]
  , armored   = "B5O;uk0005q2hiTkfH5wLEiQVDkr"
  , fill      = 0
  }

-- | A line that lost its start in transit, the first line of the capture
capCorrupt :: ByteString
capCorrupt = "M,1,1,,A,H5NLedTU0000000G46njki1p6240,0*6B"
