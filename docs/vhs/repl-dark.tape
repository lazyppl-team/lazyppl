# The REPL is the real one: cabal repl lib:lazyppl. The model file is written and loaded while recording is hidden.
# Each Sleep after a line lasts as long as the line and its output take to read at 17 characters per second, plus the
# time the command itself takes.
Output repl-dark.gif

Require cabal
Require bat

Set FontFamily "JetBrains Mono"
Set FontSize 24
Set Width 860
Set Height 700
Set Padding 20
Set TypingSpeed 35ms
Set CursorBlink false
Set WindowBar Colorful
Set BorderRadius 10
Set Margin 20
Set MarginFill "#12233A"
Set Theme { "name": "LazyPPL Dark", "background": "#0A1626", "foreground": "#E8EEF6", "cursor": "#5CD5CE", "selection": "#12233A", "black": "#0A1626", "red": "#b0486e", "green": "#00a099", "yellow": "#e46212", "blue": "#3671b2", "magenta": "#997fde", "cyan": "#5CD5CE", "white": "#E8EEF6", "brightBlack": "#A9C6EA", "brightRed": "#b0486e", "brightGreen": "#00a099", "brightYellow": "#e46212", "brightBlue": "#3671b2", "brightMagenta": "#664eff", "brightCyan": "#5CD5CE", "brightWhite": "#FFFFFF" }

Hide
Type "export BAT_THEME=ansi BAT_STYLE=plain BAT_PAGER="
Enter
Type "cat > /tmp/Model.hs <<'EOF'"
Enter
Type "import LazyPPL"
Enter
Type "import LazyPPL.Distributions"
Enter
Type "import Text.Printf (printf)"
Enter
Enter
Type "model :: Meas Double"
Enter
Type "model = do"
Enter
Type "  x <- sample (normal 0 2)   -- prior"
Enter
Type "  score (normalPdf x 1 3.5)  -- observe 3.5"
Enter
Type "  return x"
Enter
Enter
Type "-- exact posterior mean: 2.8"
Enter
Type "EOF"
Enter
Type "cabal repl lib:lazyppl"
Enter
Sleep 10s
Type ":add /tmp/Model.hs"
Enter
Sleep 3s
Type "import Text.Printf (printf)"
Enter
Sleep 1s
Type ':set prompt "\ESC[36mλ> \ESC[m"'
Enter
Ctrl+L
Sleep 1s
Show

Type ":! bat /tmp/Model.hs"
Enter
Sleep 13.9s

Type "xws <- mh 0.5 model"
Enter
Sleep 1.2s

Type "let xs = map fst (take 50000 (drop 1000 xws))"
Enter
Sleep 2.7s

Type `printf "%.2f\n" (sum xs / 50000)`
Enter
Sleep 5.4s
