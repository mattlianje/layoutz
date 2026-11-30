# layoutz (Haskell) Focus Demo: Tab and Enter move focus between a list and
# a scrolling log.

Output demos/focus.gif
Set FontSize 18
Set Width 1200
Set Height 720
Set Theme "Catppuccin Mocha"
Set TypingSpeed 0
Set Padding 16
Set Framerate 30

Hide
Type `(cd layoutz-hs && cabal -v0 build focus-demo) && clear && $(cd layoutz-hs && cabal list-bin focus-demo)`
Enter
Wait+Screen@5m /focus demo/
Sleep 300ms
Show

Sleep 700ms

Down@400ms 2
Sleep 600ms

Tab
Sleep 500ms
PageUp
Sleep 500ms
Up@60ms 8
Sleep 600ms

Tab
Sleep 500ms
Down@400ms 2
Sleep 500ms
Enter
Sleep 500ms
PageUp
Sleep 1.5s

Hide
Escape
