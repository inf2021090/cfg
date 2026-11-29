#!/usr/bin/env bash
set -e

# Dotfiles remote repository URL (use SSH if your key is set up, or HTTPS)
REPO_URL="git@github.com:inf2021090/cfg.git"
GIT_DIR="$HOME/.cfg"
BACKUP_DIR="$HOME/.config-backup"

# Helper wrapper for the bare repository
config() {
  /usr/bin/git --git-dir="$GIT_DIR/" --work-tree="$HOME" "$@"
}

# Install required packages for tracked dotfiles and window/desktop tools
install_packages() {
  echo "Installing required packages..."

  if command -v pacman >/dev/null 2>&1; then
    # Arch-based distributions
    sudo pacman -Syu --needed --noconfirm \
      alacritty \
      kitty \
      rofi \
      xmonad \
      xmonad-contrib \
      vim \
      zsh \
      feh \
      picom \
      polybar
  elif command -v apt-get >/dev/null 2>&1; then
    # Debian/Ubuntu-based distributions
    sudo apt-get update
    sudo apt-get install -y \
      alacritty \
      kitty \
      rofi \
      xmonad \
      libghc-xmonad-contrib-dev \
      vim \
      zsh \
      feh \
      picom \
      polybar
  else
    echo "Unsupported package manager. Please install packages manually:"
    echo "alacritty kitty rofi xmonad vim zsh feh picom polybar"
  fi
}

# Ignore the bare repository directory in $HOME to avoid recursion
if ! grep -qxF ".cfg" "$HOME/.gitignore" 2>/dev/null; then
  echo ".cfg" >> "$HOME/.gitignore"
fi

# Clone the repository as a bare repo if it does not exist yet
if [ ! -d "$GIT_DIR" ]; then
  git clone --bare "$REPO_URL" "$GIT_DIR"
fi

mkdir -p "$BACKUP_DIR"

# Checkout files into $HOME; back up conflicting files first if needed
if ! config checkout 2>/dev/null; then
  echo "Backing up existing files to $BACKUP_DIR..."
  config checkout 2>&1 | grep -E "^\s+" | awk '{print $1}' | while read -r file; do
    mkdir -p "$BACKUP_DIR/$(dirname "$file")"
    mv "$HOME/$file" "$BACKUP_DIR/$file"
  done
  config checkout
fi

# Hide untracked files in $HOME so `config status` stays clean
config config --local status.showUntrackedFiles no

# Persist the `config` alias in both ~/.bashrc and ~/.zshrc if present
for rc_file in "$HOME/.bashrc" "$HOME/.zshrc"; do
  if [ -f "$rc_file" ] && ! grep -q "alias config=" "$rc_file"; then
    echo "alias config='/usr/bin/git --git-dir=\$HOME/.cfg/ --work-tree=\$HOME'" >> "$rc_file"
  fi
done

# Install packages at the end or before checkout as preferred
install_packages

echo "Setup complete. Backed-up files (if any) are in $BACKUP_DIR."
