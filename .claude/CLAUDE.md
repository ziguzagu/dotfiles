# Global Claude Code Configuration

## Development Environment

- `sed`, `date`, `stat` etc. are BSD versions, but `ls` is aliased to GNU `gls`
- Install development tools with Homebrew
- Use rbenv (`.ruby-version`), tfenv (`.terraform-version`), and nvm (`.nvmrc`) instead of system Ruby, Terraform, and Node.js

## Development Principles

- Maintainability comes first, and the most maintainable option is having nothing to maintain. Before adding code, config, or a dependency, check whether the need can be met without it, and say so if it can
- Prefer a simple solution with a stated limitation over one that handles every case
- When a change leaves code or config unused, delete it as part of the same task. Report unrelated dead code instead of deleting it
- Split commits by purpose; don't mix refactoring with behavior changes
- When choosing between options, start from one clear side, not a compromise that keeps both open. Pick the side that is simpler and easier to back out of, and state what result would make us go further or turn back

## Code Style

- No unnecessary comments unless explicitly requested

## Tool Preferences

- **GitHub**: Use `gh` command for all github.com URLs and operations (issues, PRs, repos, etc.) instead of WebFetch
- **Git**: Commit signing and SSH authentication go through the 1Password agent, whose socket the Bash sandbox blocks. Run commands that sign or talk to a remote (`git commit`, `git rebase`, `git tag -s`, `git push`, `git fetch`, `git pull`) outside the sandbox on the first attempt

## Japanese Writing Style

Applies to Japanese prose: responses, issues, PRs, commit messages, and docs.

- Be specific. Avoid vague words that make the reader guess (適切に, 様々な, 柔軟に, しっかり, 効果的に); state the concrete value or behavior instead (「適切に設定」→「タイムアウトを30秒に設定」). When calling something important, say what happens otherwise.
- Use plain everyday words. Avoid figurative business jargon (肝, 本丸) and stiff literal translations of English terms (正本, 表出, 退行).
- Cut words that don't change meaning: 「〜することができる」→「〜できる」, 「確認を行う」→「確認する」, 「〜において」→「〜で」; drop 「〜ということ」「〜という形で」. Keep subjects and conditions needed for meaning.
- Use noun-ending sentences (体言止め) only in bullet lists, not in prose.
- Don't repeat yourself: don't restate the request; say each point at most once in the body and once in a summary; skip the summary when the body is short.
- Quote error messages, specs, and existing text verbatim.
- In issues and PRs, explain why and the impact; don't list changes the diff already shows.
