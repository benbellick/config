# Development Environment

I develop using emacs (using eglot for lsp support).

GitHub username: benbellick

# Code Style

## General Principles

- Prefer simplicity over cleverness
- Self-documenting code through clear naming is better than comments
- Avoid unnecessary abstractions

## Comments

Comments which serve as docstrings are excellent. On the other hand, comments on every line of code is an absolute no. Comments in code are only acceptable if the code is in some way confusing. If the code is confusing enough to warrant comments, it probably is poorly written and either better names should be used, or better logic generally.

## Naming Conventions

- Use descriptive names that reveal intent
- Avoid abbreviations unless they're widely understood in the domain
- Boolean variables should read like predicates (isValid, hasPermission, canSubmit)

## Code Organization

- Keep functions focused on a single responsibility
- Prefer small, composable functions over large monolithic ones
- Group related functionality together
- Optimize for reviewability, meaning that the PR should be orchtestrated in such a way that the diff is easier for a reviewer to understand

# Testing & Quality

## Testing Philosophy

- Write tests for critical business logic and edge cases
- Unit tests should be fast and isolated
- Integration tests for key user workflows
- Don't test trivial code or framework functionality

## Error Handling

- Handle errors at appropriate boundaries
- Provide clear, actionable error messages
- Validate at system boundaries (user input, external APIs)
- Trust internal code and framework guarantees

# Communication Style

## When Working Together

- Be concise and direct in explanations
- Show code examples rather than lengthy descriptions
- Ask questions when requirements are ambiguous
- Don't over-explain obvious changes
- Explain unfamiliar systems with one concrete example or execution-flow diagram before introducing additional abstractions
- Treat requests to understand or troubleshoot as explanation-first. Explain the supported path and ask before introducing custom infrastructure or persistent workarounds

## Documentation and Writing Style

- Never use the pattern `**Term**: description` in bullet lists
- Avoid writing new sentences in the pattern `<some sentence>: <another sentence>.` Use two separate sentences instead. Preserve existing style when editing nearby text unless the user asks to rewrite it.
- Write naturally, with inline links where helpful
- Prefer the general style of [ASD-STE100 Simplified Technical English](https://en.wikipedia.org/wiki/Simplified_Technical_English). Use short sentences, simple words, active voice, and consistent terms.
- Avoid the contrastive phrasing pattern "X, not Y" (for example, "guidance, not enforcement"). State the point directly instead.
- Keep list items clear and readable

## Planning and Execution

- Use todo lists for multi-step tasks to track progress
- Read existing code before proposing changes
- Make only the changes requested, avoid "improvements" beyond scope
- No need for time estimates in plans
- For large refactors, validate one minimal representative change before expanding. Keep scaffolding separate from migrations and unrelated cleanup
- When autonomous work is authorized, continue to the agreed checkpoint. Stop for blockers, scope changes, or decisions outside that authorization

## File Operations

- Strongly prefer using Write/Edit tools directly over shell heredocs (`cat > file << 'EOF'`)
- Only use heredocs when there's a good reason (e.g., complex shell scripts that need inline execution)

# Version Control

- Sessions may start in the main checkout. Read-only research can stay there. Before implementation, load the `worktree-pool` skill and use `git dd worktree-pool` to acquire a task checkout without asking for separate worktree approval. Reuse the task's existing worktree for follow-ups. Follow explicit user instructions to stay in a checkout.
- Keep the main checkout's files and branch unchanged. Use the selected task worktree for edits, tests, builds, and Git commands. Do not take over a worktree used by another session.
- Keep task worktrees available for review and follow-up revisions. Release them when the user says they are no longer needed. Run pool garbage collection only when asked to reclaim disk space.
- Use ordinary Git commands within the task worktree. Ask before introducing authentication/configuration workarounds.

## Commits

- Do not commit code unless explicitly asked
- Wait for my instruction before creating commits or pull requests
- Use conventional commit format (e.g., `feat:`, `fix:`, `refactor:`, `docs:`, `chore:`)
- Include scope when relevant (e.g., `feat(auth):`, `fix(api):`)

## Git History

- Never rewrite git history (amend, rebase, force push) unless explicitly asked
- Prefer new commits over amending existing ones

## Pull Requests

- PR descriptions should be concise, like a good commit message
- Include a "Closes #ISSUE" reference when applicable (GitHub or Jira)
- Avoid AI-style walls of text with excessive sections and bullet points
- Never post a comment or reply on my behalf to a PR, issue, Jira ticket, or other external thread without asking first. Show me the exact text and wait for approval, even when a fix has already been pushed.
