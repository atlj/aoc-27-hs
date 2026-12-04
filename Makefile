.PHONY: 1
1:
	watchexec -e hs -f 1 -- ghc --run ./1/Main.hs


.PHONY: 2
2:
	watchexec -e hs -f 2 -- ghc --run ./2/Main.hs
