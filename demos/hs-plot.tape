Set FontSize 26
Set Width 1000
Set Height 660
Set Theme "Catppuccin Mocha"
Set TypingSpeed 0
Set Padding 40
Set Framerate 30

Hide
Type `export PATH="$HOME/.ghcup/bin:$PATH" && cabal -v0 build plot-demo && clear && $(cabal list-bin plot-demo) && tput civis && sleep 600`
Enter
Wait+Screen@2m /7.5/
Sleep 500ms
Show
Sleep 1s
Screenshot demos/hs-plot.png
Sleep 500ms
