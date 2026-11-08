Output repl.gif

Set FontFamily "JetBrains Mono"
Set FontSize 28
Set Width 860
Set Height 780
Set Padding 20
Set TypingSpeed 35ms
Set CursorBlink false
Set WindowBar Colorful
Set BorderRadius 10
Set Margin 20
Set MarginFill "#A9C6EA"
Set Theme { "name": "LazyPPL Light", "background": "#FFFFFF", "foreground": "#002147", "cursor": "#0B9A9C", "selection": "#EBF0F6", "black": "#002147", "red": "#9f3960", "green": "#0B999B", "yellow": "#c96736", "blue": "#265E9F", "magenta": "#8253dc", "cyan": "#0B9A9C", "white": "#EBF0F6", "brightBlack": "#265E9F", "brightRed": "#9f3960", "brightGreen": "#0B999B", "brightYellow": "#c96736", "brightBlue": "#265E9F", "brightMagenta": "#451bcd", "brightCyan": "#0B9A9C", "brightWhite": "#FFFFFF" }

Hide
Type "cabal repl lib:lazyppl"
Enter
Sleep 8s
Ctrl+L
Sleep 1s
Type "import LazyPPL"
Enter
Type "import LazyPPL.Distributions"
Enter
Type "import Text.Printf (printf)"
Enter
Type ':set prompt "\ESC[36mλ> \ESC[m"'
Enter
Type ':set prompt-cont "\ESC[36m | \ESC[m"'
Enter
Ctrl+L
Sleep 1s
Show

Type ":{"
Enter
Type "let model = do"
Enter
Type "      x <- sample (normal 0 2)"
Enter
Type "      score (normalPdf x 1 3.5)"
Enter
Type "      return x"
Enter
Type ":}"
Enter
Sleep 500ms

Type "xws <- mh 0.5 model"
Enter
Sleep 3s

Type ":{"
Enter
Type "let kept = take 10000 (drop 1000 xws)"
Enter
Type "    xs = map fst kept"
Enter
Type "    sum' = Prelude.sum"
Enter
Type "    mean ys = sum' ys / len ys"
Enter
Type "    len = fromIntegral . length"
Enter
Type "    m = mean xs"
Enter
Type "    exact = 3.5 * 4 / (4 + 1) :: Double"
Enter
Type ":}"
Enter
Sleep 500ms

Type `printf "mean %.2f, exact %.2f\n" m exact`
Enter
Sleep 6s
