Output repl-dark.gif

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
Set MarginFill "#12233A"
Set Theme { "name": "LazyPPL Dark", "background": "#0A1626", "foreground": "#E8EEF6", "cursor": "#5CD5CE", "selection": "#12233A", "black": "#0A1626", "red": "#b0486e", "green": "#00a099", "yellow": "#e46212", "blue": "#3671b2", "magenta": "#997fde", "cyan": "#5CD5CE", "white": "#E8EEF6", "brightBlack": "#A9C6EA", "brightRed": "#b0486e", "brightGreen": "#00a099", "brightYellow": "#e46212", "brightBlue": "#3671b2", "brightMagenta": "#664eff", "brightCyan": "#5CD5CE", "brightWhite": "#FFFFFF" }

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
