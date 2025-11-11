PACKAGES := nvim/ tmux/ ghostty/ bin/
install:
	stow -t ~ $(PACKAGES)
uninstall:
	stow -t ~ -D $(PACKAGES)
