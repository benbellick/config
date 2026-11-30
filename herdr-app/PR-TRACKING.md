# Check session PR tracking

Use a small draft PR to check the link between a Pi conversation and Herdr's PRs panel.

1. Ask the assistant to create or review a PR in a session with the updated Herdr tracking hook and saved-links guidance loaded.
2. The assistant saves the verified URL through `saved_links`, using a name such as `PR: owner/repo#123`.
3. Open **PRs** beside **Files** and **Changes**. The selected session should show the PR with **Open** and **Copy** controls.
4. Resume the same conversation and confirm that the link remains available.

The assistant handles registration as part of the work. The panel displays the registered bookmarks. It does not scan GitHub for PRs.
