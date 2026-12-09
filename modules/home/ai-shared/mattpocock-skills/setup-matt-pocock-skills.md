
## Additional sections

Ask Sections D and E after Section C, the same way: one section, one answer, recommended answer first. Include their output in the draft of step 3 and write it in step 4.

### Section D: Language

> Explainer: which language the skills write each document in.

Recommended answer:

- **`GLOSSARY.md`**: write each term in Japanese with its English name in parentheses, as in `**注文 (Order)**:`. The English name matches the identifier the code uses. Write definitions and `_Avoid_` lines in Japanese.
- **Every other document** (ADRs, specs, tickets, wayfinder maps, questionnaires): match the language of the existing documents of that kind in the repo or tracker. With none, write Japanese, headings included.

When exploration found a `GLOSSARY.md` or ADRs in another language, propose following them instead.

Record the answer in a `## Language` section of `docs/agents/domain.md`, and add a `### Language` sub-block with a one-line summary to the `## Agent skills` block.

### Section E: Ticket template

> Explainer: `to-tickets` writes each ticket body from its built-in template unless the repo provides one of its own.

Ask whether to import a ticket template, and from which file path or URL. Recommended answer: none, unless the team already has an issue template it uses.

When the user names one:

1. Read it, then copy it to `docs/agents/issue-template.md`.
2. List its sections. Propose dropping the sections another tool is expected to fill in, such as estimates, risk scoring, and planning-hierarchy fields. Drop the ones the user confirms, along with tool-specific placeholder comments and footers.
3. Add a `### Ticket template` sub-block to the `## Agent skills` block: "Tickets follow `docs/agents/issue-template.md`."
