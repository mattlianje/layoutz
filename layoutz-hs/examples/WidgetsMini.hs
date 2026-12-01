module Main where

import Layoutz

data Model = Model (SelectList String) [String] Viewport

data Msg = Moved (SelectList String) | Picked String | Scrolled Viewport

main :: IO ()
main = runApp LayoutzApp
  { appInit = (Model (selectListOf nato) [] viewportBottom, cmdNone)
  , appUpdate = \msg (Model s ls v) -> case msg of
      Moved s'    -> (Model s' ls v, cmdNone)
      Picked w    -> (Model s (ls <> [w]) v, cmdNone)
      Scrolled v' -> (Model s ls v', cmdNone)
  , appSubscriptions = const subNone
  , appView = \(Model s ls v) -> row
      [ pane "nato" 16 (selectList Moved Picked (pick s) s)
      , pane "picked" 20 (viewport Scrolled v (map text ls))
      ] & fixedHeight 9
  }
  where
    pane name n body = box name [body & fill] & fixedWidth n
      & focusable name
      & focusStyle (fg ColorCyan . border BorderDouble)
    pick s w = text w & if selectedItem s == Just w then styleReverse else id
    nato = words "alfa bravo charlie delta echo foxtrot golf hotel india \
                 \juliett kilo lima mike november oscar papa quebec romeo \
                 \sierra tango uniform victor whiskey xray yankee zulu"
