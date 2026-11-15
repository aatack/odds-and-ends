// How the app works: a guide for each page that has one (Home, Integrations, Types), each in sections, written once
// for two readers. A person reads it on the page, as markdown, with buttons to the places it names and the keys that
// do each thing. An agent is told the tool calls instead: Home's is the MCP server's instructions, and the `paradigm`
// action answers any of them, as the page's *For bots* shows it and its Copy copies it.
//
// In the person's text, a link to `#<page>` is drawn as a button that goes there (`items`, `bots`, `types`,
// `integrations`, `log`, `phone`, `mcp`), and `#next` as one that does Next; `code` is drawn as a key.

export type Reader = 'human' | 'agent'
export type Guide = 'home' | 'integrations' | 'types'
export const GUIDES: Guide[] = ['home', 'integrations', 'types']

export function guide(page: Guide, reader: Reader): string {
  /** The same point, as each reader acts on it. */
  const say = (human: string, agent: string) => (reader === 'human' ? human : agent)
  return page === 'home' ? home(say) : page === 'integrations' ? integrations(say) : types(say)
}

type Say = (human: string, agent: string) => string

// Home follows the workflow, which is the source of truth for the whole app: a loop of get the next thing, read what
// you need, act, hand it on. Starting something new sits outside the loop, as the way into it. Each other guide sits
// under one step (Types under reading, Integrations under handing on), and what fits no step is in *Other things*, to
// move into a step or take out of the app. Sections are split by rules, so the breaks show.
function home(say: Say): string {
  return `${say(
    `YAWN shows you the next thing that needs you, with what you need to decide. You give your input, then give it to the next person, bot or script.`,
    `This app shows a person the next thing that needs them, with what they need to decide. They give their input, then give it to the next person, bot or script. You are one of the bots it goes to, and your work follows the same loop.`,
  )}

**The loop:**

1. **Get the next thing.**
2. **Read what you need.**
3. **Act.**
4. **Hand it on, or close it.**

New work comes into the loop from outside: see *Start something new*.

---

## 1. Get the next thing

Items assigned to you are your list.

${say(
  `- [Next](#next) (\`Ctrl+Enter\`) opens the next item on your list: the one you have had longest, skipping what you looked at in the last 30 minutes.
- [Assignments](#items) (\`Ctrl+L\`) shows your whole list, then what you own, then what is pinned to you.`,
  `- The app runs you on one topic at a time from your list. Your prompt gives its id and what is new in it. Read it with get_item.
- To find other work: items_waiting_on, next_for_human, list_items.`,
)}

---

## 2. Read what you need

What you need is in the item, or pinned beside it. Most items are **topics**: something said, a thing to do, or a note. The first line is its name. A topic is a **task** while someone owns it, and **blocked** while someone has it.${say(
  '',
  ` A topic's \`open\` only makes it a checkbox in a tree of notes: true unticked, false ticked.`,
)}

A topic has three places to read:

- **Comments**: its chat, and its history.
- **Notes**: a tree of topics: what it knows now. A plan, a checklist, a write-up.
- **Pins**: the items that help you act: a pull request, a link, a file, a split-off topic, where it came from.

Each item opens in one **view**: **Comments**, **Notes**, **Split** (notes and comments side by side), **Focus** (the item itself: a file, a pull request, a Slack thread), **Assignments** (for a person or bot) or **Pins**. Its \`display\` sets the view; if none, its type does. ${say(
  `To change it, press the item's header, or right-click it and use *Open*.`,
  `get_item with \`size: focus\` reads it as its view shows it. set_value \`display\` changes it for everyone.`,
)}

Links, pull requests, files, Slack messages and channels, bots, scripts and people can all be pinned or added. ${say(
  `[Types](#types) explains each.`,
  `The types guide (paradigm with \`page: types\`) explains each; item_types gives their params.`,
)}

---

## 3. Act

Do the work in the app when you can, so the next person sees it.

- **Write in the chat.** ${say(
  `Type at the bottom, \`Enter\` to send. \`Tab\` changes what is added. The record button lets you speak ([Deepgram](#integrations)).`,
  `add_items on the topic: a comment (text only), a script, or a task (with \`assignees\`).`,
)}
- **Change the notes.** ${say(
  `In the tree: \`Enter\` adds a note, \`?\` a checkbox, \`/\` a heading, \`e\` edits, \`w\`/\`s\` move.`,
  `add_items with \`via: notes\`, one point to a note; set display to notes, and say what you did in the comments.`,
)} Checkboxes mark what still needs working on: ${say(
  `leave the parts you want a bot to work on unticked.`,
  `when you act on a topic's notes, work on its unticked ones (\`open: true\`), and tick each (set_value \`open\` false) as it is done.`,
)}
- **Split off work.** Add a topic in the chat with assignees. It is pinned to the topic, and does not block it.
- **Pin what will help later.** ${say(`Right-click an item: *Pin to*.`, `The pin action, or \`pin: true\` in add_items.`)}
- **Run a type's scripts** from the item's right pane.${say('', ' To make one, set_owner a script to the type\'s name ("topic", "bot"…).')}

Changes outside the app (a post, a merge, a message) happen only when a person asks.

---

## 4. Hand it on, or close it

When your part is done, give it to the next person, bot or script. Don't keep what someone else can move on.${say('', ' Ask a person only what nobody else can answer, in one direct question.')}

${say(
  `Assign it from the top right of the topic, by right-click *Assign to*, or by writing \`@name\` in the chat.`,
  `Assign with the assign action, or \`assign\` in your update (list_people, list_bots).`,
)}

- **A person**: it goes on their list, and Next shows it to them.
- **A bot**: a Claude session with a name, instructions and its own folder. It works, then hands it on.${say(' See [Bots](#bots).', '')}
- **A script**: a bot without a model, in JavaScript, free to run. Use one to wait (a Slack message, a merged PR) or for repeated work. ${say(
  `[Integrations](#integrations) shows what they can watch.`,
  `The integrations guide (paradigm with \`page: integrations\`) shows what they can watch; run_script runs code once.`,
)}

**When bots and scripts wake.** Each minute, each runs on its first due item, oldest first. An item is due when it was just given to them, someone wrote in it while they ran, their cycle has passed (30 minutes by default), or ${say(`you pressed *Wake now*.`, `a person woke them.`)} ${say(
  `When a run ends, the item goes where the run said, else back to its owner.`,
  `With no \`assign\` in your update, it goes back to its owner; assign it to yourself to keep it.`,
)}

**Owners.** The owner closes it out. A topic gets one when it is first given to someone: whoever gave it${say('', " (a bot's: the owner of the topic it is in, or the bot's own)")}. A bot or script is owned by whoever made it. It goes back to the owner when a bot lets it go.

**Close it** when nothing is left to do. ${say(
  `Press *Close* in the right pane, or \`Ctrl+Shift+Enter\` (close, then Next). *Take it on* (*Reopen*, for a bot or script) makes you its owner and assignee again.`,
  `close_item, only when a person asks.`,
)} Closing takes off its owner and assignees; nothing in it changes.

---

## Start something new

New work comes in from outside the loop, and joins it once someone has it.

${say(
  `- In [Assignments](#items), type a title and press \`Tab\`.
- In a chat, split off work (step 3).`,
  `- add_items with no item_id (or \`detached: true\`) makes a topic in no other topic.
- Give it assignees, or it is only a note.`,
)}

---

## Other things

These fit no step yet. Each will move into a step, or out of the app.

${say(
  `- The [Edit log](#log) shows each change and who made it. *Debug* shows all an item holds.
- [Phone](#phone): the app on your phone.
- [MCP](#mcp): other apps can connect to YAWN.
- Keys:

| Keys | What they do |
| --- | --- |
| \`Ctrl+Enter\` | [Next](#next) |
| \`Ctrl+Shift+Enter\` | Close the item on screen, then Next |
| \`Ctrl+L\` | [Assignments](#items); again for its search line |
| \`Ctrl+F\` | Find in the view |
| \`Ctrl+W\`, \`Alt+Left\` | Back |
| \`Alt+Right\` | Forward |
| Right-click | Open, copy, pin, assign, or act on any item |`,
  `- activity_log and edit_log show what has happened.
- settings lists what bots can change (how many run at once, the GitHub default repo); set_setting changes one.`,
)}
`
}

function integrations(say: Say): string {
  return `${say(
  'This guide is part of step 4 on [Home](#home), *Hand it on*. Bots and scripts use these integrations to watch and act outside the app: for example, a script that waits for a pull request to merge.',
  "This guide is part of step 4 of the paradigm, *Hand it on*. Bots and scripts use these integrations to watch and act outside the app: for example, a script that waits for a pull request to merge.",
)}

## What the app reaches outside

Each integration is set up once, ${say('on this page', 'by a person on the Integrations page')}. Reading through one is always fine; changing anything outside (a comment, a merge, an issue) happens only when a person has asked for it${say(', and bots are told so', ': those tools are marked unsafe')}.

## Claude

Runs the bots: each is a \`claude\` session on this machine${say(
  `. *Trust bot folders* marks the bots' folders, and the repos in them, as trusted, so Claude Code reads their \`.claude/settings.json\`.`,
  ', in a folder of its own, with this app as its "workflows" MCP server.',
)}

## GitHub

Pull requests, issues and the REST API, through the \`gh\` CLI on this machine, signed in as whoever \`gh\` is logged in as. A pull request's link in a note becomes a **github_pr** item, which shows its state and checks. The default repo is the one used when none is named.
${say(
  '',
  `
- Reading: github_pr_list, github_pr_view, github_pr_checks, github_pr_diff, github_issue_list, github_issue_view, github_api_get.
- Unsafe (only when asked): github_pr_comment, github_pr_merge, github_pr_automerge, github_issue_comment, github_issue_create.
- The default repo is one of the settings: settings lists it, set_setting changes it.`,
)}

## Slack

Read only: the app never posts. It reads with a person's user token, one per workspace. ${say(
  `Paste a Slack message's link into an empty chat input, or write it in a note, and it is pulled in as a **slack_message**, shown as Slack shows it, with its thread. A **slack_channel** is a channel over a stretch of time. Channels you follow show on your [Assignments](#items).`,
  `A Slack link in a person's note becomes a **slack_message** item by itself; add one with add_items (its link, or channel and ts), or a **slack_channel** (a channel from a time).
- Reading: slack_workspaces, slack_channels, slack_message, slack_messages, slack_messages_around, slack_channel_history, slack_thread, slack_replies, slack_search.`,
)}

## Deepgram

${say(
  "Speech to text for the chat input's record button: what you say is sent as you finish each sentence. It needs an API key from Deepgram's console.",
  "Speech to text for a person's record button in the chat input. Nothing for bots to call: a recording arrives as the person's comments.",
)}
${say(
  `
## Your phone

The same app, on your phone, over Tailscale: set it up on [Phone](#phone).`,
  '',
)}
`
}

function types(say: Say): string {
  return `${say(
  'This guide is part of step 2 on [Home](#home), *Read what you need*. It tells you about each type of item that you can find in a topic, or pinned beside it.',
  'This guide is part of step 2 of the paradigm, *Read what you need*. It tells you about each type of item that you can find in a topic, or pinned beside it.',
)}

## Items and their types

Everything in the app is an item, and every item has a type. What is the same for all of them: who made it and when, who owns it and who has it, whether it is done, its comments, notes and pins, and the views it can be seen in. What differs is what it holds, how it is shown, and what can be done to it.

## The types

- **topic**: what people write: something said (a comment), a thing to be done (a task: someone owns it), a note in a tree. It opens on its comments, unless its display says.
- **bot**: a Claude session with a name and instructions, working on what is assigned to it. It opens on its assignments.
- **script**: a bot without a model: JavaScript, run on what is assigned to it, or on a press. It opens on its comments.
- **user**: a person who signs in, by username. Things are assigned to people as to bots.
- **link**: a web page. A URL in a note becomes one, so the same page is one item wherever it is mentioned.
- **github_pr**: a GitHub pull request, from its link: its state, checks and comments.
- **file**: a file on this machine, shown whole: an image, text, a PDF or a Word document.
- **slack_message**: a Slack message, from its link, shown with its thread.
- **slack_channel**: a Slack channel over a stretch of time.

A bot, a script and a person stay open for as long as they last (removing one closes it); every other item is done as it is added, and a topic is a task only while someone owns or has it.

## What can be done to each

Every type has the app's own actions (Close or Reopen, and the type's own), and then the scripts it owns: ${say(
  `each is offered in the right pane of every item of that type, to press. *New script* below makes one for a type.`,
  `set_owner a script to a type's name ("topic", "bot"…) and it is offered in the right pane of every item of that type, and run on that item when pressed, with it as \`item\`.`,
)}
${say(
  '',
  `
item_types gives each type's params (as JSON Schema), what it resolves with, and a script's exact shape. add_items makes any of them.`,
)}
`
}

/** What an agent connected over MCP is told: the server's instructions, and the `paradigm` action. */
export const PARADIGM = guide('home', 'agent')
