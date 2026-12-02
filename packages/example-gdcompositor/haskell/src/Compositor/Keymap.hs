-- | Turns the keys of Godot into the key codes of Linux, which Wayland uses.
module Compositor.Keymap
  ( evdevKey,
    evdevButton,
  )
where

import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)

-- | The Linux code (@KEY_*@ of @linux/input-event-codes.h@) of the physical key
-- with the given Godot @Key@ value.
evdevKey :: Int64 -> Maybe Word32
evdevKey key = Map.lookup key keys

keys :: Map.Map Int64 Word32
keys =
  Map.fromList $
    -- KEY_A to KEY_Z
    zip
      [65 ..]
      [30, 48, 46, 32, 18, 33, 34, 35, 23, 36, 37, 38, 50, 49, 24, 25, 16, 19, 31, 20, 22, 47, 17, 45, 21, 44]
      -- KEY_0 to KEY_9
      ++ zip [48 .. 57] [11, 2, 3, 4, 5, 6, 7, 8, 9, 10]
      -- KEY_F1 to KEY_F12
      ++ zip [4194332 ..] ([59 .. 68] ++ [87, 88])
      ++ [ (32, 57), -- space
           (39, 40), -- apostrophe
           (44, 51), -- comma
           (45, 12), -- minus
           (46, 52), -- period
           (47, 53), -- slash
           (59, 39), -- semicolon
           (61, 13), -- equal
           (91, 26), -- bracket left
           (92, 43), -- backslash
           (93, 27), -- bracket right
           (96, 41), -- grave
           (4194305, 1), -- escape
           (4194306, 15), -- tab
           (4194308, 14), -- backspace
           (4194309, 28), -- enter
           (4194310, 96), -- keypad enter
           (4194311, 110), -- insert
           (4194312, 111), -- delete
           (4194317, 102), -- home
           (4194318, 107), -- end
           (4194319, 105), -- left
           (4194320, 103), -- up
           (4194321, 106), -- right
           (4194322, 108), -- down
           (4194323, 104), -- page up
           (4194324, 109), -- page down
           (4194325, 42), -- shift
           (4194326, 29), -- control
           (4194327, 125), -- meta
           (4194328, 56), -- alt
           (4194329, 58) -- caps lock
         ]

-- | The Linux code (@BTN_*@) of the mouse button with the given Godot
-- @MouseButton@ value: left, right and middle.
evdevButton :: Int64 -> Maybe Word32
evdevButton 1 = Just 0x110
evdevButton 2 = Just 0x111
evdevButton 3 = Just 0x112
evdevButton _ = Nothing
