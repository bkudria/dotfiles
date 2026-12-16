# Setting Up a Home

How to give a project a home for the types that have none: tasks, ideas, goals or vision. What suits depends on the project and the user, so each choice is put to the user with a recommendation.

## 1. Agree the form

| Type | Usual forms |
|------|-------------|
| Tasks | `TASKS.md`, or a directory with one file per task |
| Ideas | `IDEAS.md`, or a directory with one file per idea or per domain |
| Goals | `GOALS.md`, or a section in `AGENTS.md`, `CLAUDE.md` or the README |
| Vision | The opening of the README, or a file of its own |

- Recommend extending a place the project already has over adding a file, and follow its conventions for location and format, such as a `docs/` directory or Org files.
- Recommend one file while entries are few and short, and a directory once each needs room of its own.
- The user may prefer a tool or a service. Use what they name.

Ask with AskUserQuestion, one question per type. A type the user turns down is a refusal: save it as SKILL.md says, and set up the rest.

## 2. Record where it is

In the user's own repo, ask whether `AGENTS.md` or `CLAUDE.md` should say where the new home is, in the same call as the form. On a yes, add a line to the one the project uses; where one links to or imports the other, edit the one that holds the text. On a no, leave both alone, and save the location to memory only if a search of the project would not find it.

## 3. Draft the content

Draft from what the repo shows and this run found, show the draft, and write it once the user agrees.

- **Tasks and ideas:** open with one line saying what belongs there. Add entries only for work the user wants kept; proposals they did not pick stay out unless they ask.
- **Goals and vision:** draft from the README, the code and its history, and say what each statement rests on. The user corrects it: a goal nobody holds misleads every later ranking.

Then commit under the repo's rules, and stop.

## A repo that is not the user's

Set up only tasks and ideas, as the user's private notes:

- Keep the files out of git: add them to the file that `git rev-parse --git-path info/exclude` names, never to `.gitignore`.
- Say where they are in `CLAUDE.local.md`, and exclude that too unless git already ignores or tracks it.
- Change no file the project tracks, other than a tracked `CLAUDE.local.md`, and commit nothing.
