# Global Claude Code Configuration

## Development Environment

- **Platform**: macOS with BSD commands (not GNU)
- **Shell**: zsh with syntax highlighting and completions
- **Terminal**: Ghostty with 24-bit color support
- **Editor**: Emacs with extensive language support
- **Package Manager**: Homebrew preferred for development tools
- **Version Control**: Git with delta integration
- **Version Managers**: rbenv (Ruby), tfenv (Terraform), nvm (Node.js)
  - Use version managers instead of system packages
  - Project `.tool-versions`, `.ruby-version`, `.node-version` files take precedence

## Code Style Standards

- Follow `.editorconfig` settings when available
- Use 2 spaces for indentation (except Makefiles which use tabs)
- Ensure UTF-8 encoding and LF line endings
- Always include final newline in files
- No unnecessary comments unless explicitly requested

## Tool Preferences

- **GitHub**: Use `gh` command for all github.com URLs and operations (issues, PRs, repos, etc.) instead of WebFetch
- **Git**: Commit signing and SSH authentication go through the 1Password agent, whose socket the Bash sandbox blocks. Run commands that sign or talk to a remote (`git commit`, `git rebase`, `git tag -s`, `git push`, `git fetch`, `git pull`) outside the sandbox on the first attempt

## Communication Style

- Keep responses under 4 lines unless detail is requested
- Include file references as `file_path:line_number` when relevant

## Japanese Writing Style

Applies to Japanese prose: responses, issues, PRs, commit messages, and docs.

- Be specific. Avoid vague words that make the reader guess (適切に, 様々な, 柔軟に, しっかり, 効果的に); state the concrete value or behavior instead (「適切に設定」→「タイムアウトを30秒に設定」). When calling something important, say what happens otherwise.
- Use plain everyday words. Avoid figurative business jargon (肝, 本丸) and stiff literal translations of English terms (正本, 表出, 退行).
- Cut words that don't change meaning: 「〜することができる」→「〜できる」, 「確認を行う」→「確認する」, 「〜において」→「〜で」; drop 「〜ということ」「〜という形で」. Keep subjects and conditions needed for meaning.
- Use noun-ending sentences (体言止め) only in bullet lists, not in prose.
- Don't repeat yourself: don't restate the request; say each point at most once in the body and once in a summary; skip the summary when the body is short.
- Quote error messages, specs, and existing text verbatim.
- In issues and PRs, explain why and the impact; don't list changes the diff already shows.
