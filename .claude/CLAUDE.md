# Global Claude Code Configuration

## Development Environment

- `sed`, `date`, `stat` etc. are BSD versions, but `ls` is aliased to GNU `gls`
- Install development tools with Homebrew
- Use rbenv (`.ruby-version`), tfenv (`.terraform-version`), and nvm (`.nvmrc`) instead of system Ruby, Terraform, and Node.js

## Development Principles

- Before adding code, config, or a dependency, check whether the need can be met without it, and say so if it can. The most maintainable option is having nothing to maintain
- Prefer a simple solution with a stated limitation over one that handles every case, as long as the uncovered cases cause no real harm today. State the limitation in the PR or issue
- When a change leaves code or config unused, delete it as part of the same task. Report unrelated dead code instead of deleting it
- Don't write a comment that would have to be updated on its own, with no change needed in the code it sits on (lists of callers, values defined elsewhere, the progress of an issue or another system). A comment on why the code is the way it is, including an external quirk it works around, is fine
- Don't copy an existing pattern that makes code harder to read just because it is already there. Refactor the part you would have copied in an earlier commit, and report the rest
- Split commits by purpose, and separate what a reviewer can skim from what needs careful review. Put the skimmable commits first (refactoring, renames, tests for existing behavior) and the behavior change last. Reading the subjects in order should show where the change is heading
- When choosing between options, commit to one instead of proposing or building something that keeps several alive (a flag, an extra layer, a parallel implementation). Pick the simpler one; if equally simple, the one cheaper to drop. State what result would make us go further with it and what would make us drop it. This keeps the next decision to "how far" or "keep or drop", never "which way"
- Treat requirements in an issue as a starting point chosen the same way. If one doesn't hold during implementation, raise it with the reason and an alternative instead of silently following or deviating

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
