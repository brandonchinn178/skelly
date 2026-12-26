module Skelly.Core.Utils.Term (
  -- * Colors
  blue,
  gray,
  red,
  yellow,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import System.Console.ANSI (
  ColorIntensity (..),
  ConsoleLayer (..),
  SGR (..),
  setSGRCode,
 )
import System.Console.ANSI qualified as ANSI

type TextWrapper = Text -> Text

wrapSGR :: [SGR] -> TextWrapper
wrapSGR codes s =
  Text.concat
    [ Text.pack $ setSGRCode codes
    , s
    , Text.pack $ setSGRCode [Reset]
    ]

blue :: TextWrapper
blue = wrapSGR [SetColor Foreground Vivid ANSI.Blue]

gray :: TextWrapper
gray = wrapSGR [SetPaletteColor Foreground 8]

red :: TextWrapper
red = wrapSGR [SetColor Foreground Vivid ANSI.Red]

yellow :: TextWrapper
yellow = wrapSGR [SetColor Foreground Dull ANSI.Yellow]
