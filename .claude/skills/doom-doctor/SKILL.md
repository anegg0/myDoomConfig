---
name: doom-doctor
description: Run doom doctor diagnostics and summarize issues with actionable fixes
---

Run `doom doctor` and analyze the output.

For each warning or error:
1. Explain what it means in plain language
2. Provide the exact fix (command or config change)
3. Note if it's safe to ignore

Group issues by severity:
- **Critical** — blocks startup or causes data loss
- **Warning** — degrades experience or causes unexpected behavior
- **Info** — cosmetic or optional improvements

If doom doctor passes clean, confirm the config is healthy and suggest any optional improvements visible from the output.
