# CLAUDE.md

## Repository Overview

Personal dotfiles repository. Manages development environment configuration through symlinked files using a Makefile-based installation system.

## Brewfile Management Rules
- All `brew` and `cask` entries must be sorted alphabetically within their groups (brew, cask, font)
- Inline comments are acceptable for packages that need explanation
- Maintain consistent formatting with single quotes around package names

## Common Patterns & Anti-Patterns

### Preferred Patterns
- Use Makefile targets for orchestration (not shell scripts)
- Symlink approach for dotfiles (never copy files)
- XDG-style .config directory structure when applicable

### Anti-Patterns to Avoid
- Direct file copies instead of symlinks
- Mixed package managers (avoid npm global installs, pip --user, etc.)
- Unsorted Brewfile entries
- Creating dotfiles outside tracked directories
- Hardcoded absolute paths (use $HOME or ~ variables)

## Review Criteria

When reviewing changes to this repository, verify:
- Brewfile entries are alphabetically sorted within their groups
- New configuration files follow XDG standards (.config/ when applicable)
- Make targets are documented in help output
- Custom scripts are executable and added to .local/bin/
- Symlink paths correctly mirror repository structure to $HOME
- No hardcoded absolute paths (use $HOME variable)
