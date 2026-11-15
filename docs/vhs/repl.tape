# The REPL is the real one: cabal repl lib:lazyppl. The model file is written and loaded while recording is hidden.
# Each Sleep after a line lasts as long as the line and its output take to read at 17 characters per second, plus the
# time the command itself takes.
Output repl.gif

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
Set MarginFill "#A9C6EA"
Set Theme { "name": "LazyPPL Light", "background": "#FFFFFF", "foreground": "#002147", "cursor": "#0B9A9C", "selection": "#EBF0F6", "black": "#002147", "red": "#9f3960", "green": "#0B999B", "yellow": "#c96736", "blue": "#265E9F", "magenta": "#8253dc", "cyan": "#0B9A9C", "white": "#EBF0F6", "brightBlack": "#265E9F", "brightRed": "#9f3960", "brightGreen": "#0B999B", "brightYellow": "#c96736", "brightBlue": "#265E9F", "brightMagenta": "#451bcd", "brightCyan": "#0B9A9C", "brightWhite": "#FFFFFF" }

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
