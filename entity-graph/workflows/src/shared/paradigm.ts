// How the app works: a guide for each page that has one (Help, Integrations, Types), each in sections, written once
// for two readers. A person reads it on the page, as markdown, with buttons to the places it names and the keys that
// do each thing. An agent is told the tool calls instead: Home's is the MCP server's instructions, and the `paradigm`
// action answers any of them, as the page's *For bots* shows it and its Copy copies it.
//
// In the person's text, a link to `#<page>` is drawn as a button that goes there (`items`, `bots`, `types`,
// `integrations`, `log`, `phone`, `mcp`), and `#next` as one that does Next; `code` is drawn as a key.

export type Reader = 'human' | 'agent'
export type Guide = 'home' | 'integrations' | 'types' | 'scripts'
export const GUIDES: Guide[] = ['home', 'integrations', 'types', 'scripts']

export function guide(page: Guide, reader: Reader): string {
  /** The same point, as each reader acts on it. */
  const say = (human: string, agent: string) => (reader === 'human' ? human : agent)
  return page === 'home' ? home(reader) : page === 'integrations' ? integrations(say) : page === 'scripts' ? SCRIPTS_GUIDE : types(say)
}

type Say = (human: string, agent: string) => string

// Home follows the workflow, which is the source of truth for the whole app: a loop of get the next thing, read what
// you need, act, hand it on. Starting something new sits outside the loop, as the way into it. Each other guide sits
// under one step (Types under reading, Integrations under acting), and what fits no step is in *Other things*, to
// move into a step or take out of the app.
//
// It is a list of sections, each with the same title for both readers. A person sees each as a card: short, with
// buttons to the pages that say more. A bot is told them all, in order, as numbered sections with the tool calls.

/** One of Home's sections: a card for a person, a section for a bot. `step` is its place in the loop, if it has one. */
export type HomeSection = { title: string; step?: number; body: string }

export function homeSections(reader: Reader): HomeSection[] {
  const say = (human: string, agent: string) => (reader === 'human' ? human : agent)
  return [
    {
      title: 'How it works',
      body: say(
        `YAWN shows you the next thing that needs your attention, gives you the information you need to make a decision, then lets you execute that decision.

Then you give it to the next person, bot or script, and go on to your next thing.`,
        `This app shows a person the next thing that needs them, with what they need to decide. They give their input, then give it to the next person, bot or script. You are one of the bots it goes to, and your work follows the same loop.

**The loop:**

1. **Get the next thing.**
2. **Read what you need.**
3. **Act.**
4. **Hand it on, or drop it.**

New work comes into the loop from outside: see *Start something new*.`,
      ),
    },
    {
      title: 'Get the next thing',
      step: 1,
      body: say(
        `Press [Next](#next), or \`Ctrl+Enter\`. It opens the item you have had longest.

Your whole list is in [Inbox](#items) (\`Ctrl+L\`).`,
        `Items assigned to you are your list.

- The app runs you on one topic at a time from your list. Your prompt gives its id and what is new in it. Read it with get_item.
- To find other work: items_waiting_on, next_for_human, list_items.`,
      ),
    },
    {
      title: 'Read what you need',
      step: 2,
      body: say(
        `- The **chat**: its history.
- The **notes**: what it knows now.
- The **pins**, beside it: what helps you act. A pull request, a link, a file.

Press the item's header to change the view.

More: [Types](#types), for what can be pinned.`,
        `What you need is in the item, or pinned beside it. Most items are **topics**: something said, a thing to do, or a note. The first line is its name. A topic is a **task** while someone owns it; its assignees are who has it now. A topic's \`open\` only makes it a checkbox in a tree of notes: true unticked, false ticked.

A topic has three places to read:

- **Comments**: its chat, and its history.
- **Notes**: a tree of topics: what it knows now. A plan, a checklist, a write-up.
- **Pins**: the items that help you act: a pull request, a link, a file, a split-off topic, where it came from.

Each item opens in one **view**: **Comments**, **Notes**, **Split** (notes and comments side by side), **Focus** (the item itself: a file, a pull request, a Slack thread), **Inbox** (\`assignments\`: a person's or bot's list) or **Pins**. Its \`display\` sets the view; if none, its type does. get_item with \`size: focus\` reads it as its view shows it. set_value \`display\` changes it for everyone.

Links, pull requests, files, Slack messages and channels, bots, scripts and people can all be pinned or added. The types guide (paradigm with \`page: types\`) explains each; item_types gives their params.`,
      ),
    },
    {
      title: 'Act',
      step: 3,
      body: say(
        `Do the work here, so the next person sees it:

- Write in the chat.
- Change the notes. Unticked checkboxes are what is still to do.
- Split off work: a task in the chat, with someone to do it.
- Pin what will help later: right-click, *Pin to*.

Integrations bring Slack, GitHub and more into YAWN, so you can act on them without changing windows.

More: [Integrations](#integrations).`,
        `Do the work in the app when you can, so the next person sees it.

- **Write in the chat.** add_items on the topic: a comment (text only), a script, or a task (with \`assignees\`).
- **Change the notes.** add_items with \`via: notes\`, one point to a note; set display to notes, and say what you did in the comments. Shape them as a tree, not a flat list: a heading (\`section: true\`) holds what is under it, a note's first line is a short title, and its detail (problem, fix, options, evidence) goes in notes under it, one point each (a topic's \`notes\` param nests them as it is made; move_item with \`into: notes\` moves a note under another; an item may sit in several places, so link to what exists elsewhere with \`write\` rather than copying it). Keep each note to a line or two: a long one is a parent waiting to be split. Checkboxes mark what still needs working on: when you act on a topic's notes, work on its unticked ones (\`open: true\`), and tick each (set_value \`open\` false) as it is done.
- **Split off work.** Add a topic in the chat with assignees. It is pinned to the topic, and does not block it.
- **Pin what will help later.** The pin action, or \`pin: true\` in add_items.
- **Run a type's scripts** from the item's right pane. To make one, set_owner a script to the type's name ("topic", "bot"…).
- **Use the integrations.** The GitHub and Slack tools read and act outside the app without leaving it. The integrations guide (paradigm with \`page: integrations\`) lists them.

Changes outside the app (a post, a merge, a message) happen only when a person asks.`,
      ),
    },
    {
      title: 'Hand it on, or drop it',
      step: 4,
      body: say(
        `Give it to:

- a **person**, for their list;
- a **bot**, to work on it;
- a **script**, to wait for something: a Slack message, a merged PR.

Write @name in the chat, or use the top right. Nothing left to do? Press *Drop*, or \`Ctrl+Shift+Enter\` to drop it and go Next.

More: [Bots](#bots).`,
        `When your part is done, give it to the next person, bot or script. Don't keep what someone else can move on. Ask a person only what nobody else can answer, in one direct question.

Assign with the assign action, or \`assign\` in your update (list_people, list_bots).

- **A person**: it goes on their list, and Next shows it to them.
- **A bot**: a Claude session with a name, instructions and its own folder. It works, then hands it on.
- **A script**: a bot without a model, in JavaScript, free to run. Use one to wait (a Slack message, a merged PR, through the integrations) or for repeated work; run_script runs code once.

**When bots and scripts wake.** Each minute, each runs on its first due item, oldest first. An item is due when it was just given to them, someone wrote in it while they ran, their cycle has passed (30 minutes by default), or a person woke them. With no \`assign\` in your update, it goes back to its owner; assign it to yourself to keep it.

**Owners.** The owner sees it through. A topic gets one when it is first given to someone: whoever gave it (a bot's: the owner of the topic it is in, or the bot's own). A bot or script is owned by whoever made it. It goes back to the owner when a bot lets it go.

**Drop it** when nothing is left to do, only when a person asks: unlink its owner and assignees with write (\`link(owner, X, owns, removed)\`, \`link(X, who, assignees, removed)\`), or \`drop\` in your update. Nothing in it changes. There is no open or closed: only who owns it and who has it.`,
      ),
    },
    {
      title: 'Start something new',
      body: say(
        `New work joins the loop from outside.

- In [Inbox](#items), type a title and press \`Tab\`.
- Or split off work in a chat.

Give it to someone, and it is in the loop.`,
        `New work comes in from outside the loop, and joins it once someone has it.

- add_items with no item_id (or \`detached: true\`) makes a topic in no other topic.
- Give it assignees, or it is only a note.`,
      ),
    },
    {
      title: 'Other things',
      body: say(
        `These fit no step yet.

- [Edit log](#log): each change, and who made it.
- [Phone](#phone): YAWN on your phone.
- [MCP](#mcp): other apps can connect to YAWN.

| Keys | What they do |
| --- | --- |
| \`Ctrl+Enter\` | Next |
| \`Ctrl+Shift+Enter\` | Drop, then Next |
| \`Ctrl+L\` | Inbox |
| \`Ctrl+W\` | Back |
| Right-click | Act on any item |`,
        `These fit no step yet. Each will move into a step, or out of the app.

- activity_log and edit_log show what has happened.
- settings lists what bots can change (how many run at once, the GitHub default repo); set_setting changes one.`,
      ),
    },
  ]
}

/** Home as one markdown text: the sections in order, split by rules, the loop's steps numbered. */
function home(reader: Reader): string {
  const [intro, ...rest] = homeSections(reader)
  const heading = (s: HomeSection) => `## ${s.step ? `${s.step}. ` : ''}${s.title}`
  return [intro.body, ...rest.map((s) => `${heading(s)}\n\n${s.body}`)].join('\n\n---\n\n') + '\n'
}

/**
 * The Integrations guide in parts: its opening, then a section for each integration, keyed by the integration's id
 * (`claude` for Claude Code). The page shows the opening at its top and each section in its integration's card; a bot
 * is told them all, in order.
 */
export function integrationGuide(reader: Reader): { intro: string; sections: { key: string; title: string; body: string }[] } {
  const say = (human: string, agent: string) => (reader === 'human' ? human : agent)
  const intro = `${say(
  'This guide is part of step 3 on [Help](#home), *Act*. Integrations bring the world outside into YAWN, so you can read it and act on it without changing windows. Scripts use them too, to wait for something, such as a pull request to merge.',
  'This guide is part of step 3 of the paradigm, *Act*. Integrations bring the world outside into the app, so you can read it and act on it without leaving. Scripts use them too, to wait for something, such as a pull request to merge.',
)}

## What the app reaches outside

Each integration is set up once, ${say('on this page', 'by a person on the Integrations page')}. Reading through one is always fine; changing anything outside (a comment, a merge, an issue) happens only when a person has asked for it${say(', and bots are told so', ': those tools are marked unsafe')}.${say(
  `

The same app is on your phone, over Tailscale: set it up on [Phone](#phone).`,
  '',
)}`
  const sections = [
    {
      key: 'claude',
      title: 'Claude',
      body: `Runs the bots: each is a \`claude\` session on this machine${say(
  `. *Trust bot folders* marks the bots' folders, and the repos in them, as trusted, so Claude Code reads their \`.claude/settings.json\`.`,
  ', in a folder of its own, with this app as its "workflows" MCP server.',
)}`,
    },
    {
      key: 'github',
      title: 'GitHub',
      body: `Pull requests, issues and the REST API, through the \`gh\` CLI on this machine, signed in as whoever \`gh\` is logged in as. A pull request's link in a note becomes a **github_pr** item, which shows its state and checks. The default repo is the one used when none is named.
${say(
  '',
  `
- Reading: github_pr_list, github_pr_view, github_pr_checks, github_pr_diff, github_issue_list, github_issue_view, github_api_get.
- Unsafe (only when asked): github_pr_comment, github_pr_merge, github_pr_automerge, github_issue_comment, github_issue_create.
- The default repo is one of the settings: settings lists it, set_setting changes it.`,
)}`,
    },
    {
      key: 'google_calendar',
      title: 'Google Calendar',
      body: `Read only: your own calendar's events and when you are busy, from its secret iCal address. ${say(
  `Set it up on the [Integrations](#integrations) page: paste the calendar's secret iCal address.`,
  `
- Reading: calendar_list, calendar_events (a time range, soonest first, with \`search\`), calendar_event (one in full: attendees, description, links), calendar_freebusy (your busy times).
- Only your own calendar: not colleagues'. Times are ISO times or dates. Not set up, each tool says so: ask a person to set it up.`,
)}`,
    },
    {
      key: 'computers',
      title: 'Computers',
      body: `Linux desktops in the cloud (E2B), driven by screenshot, mouse and keyboard. Each is a **computer** item, whose view shows its screen live and whether it is running, paused or stopped. ${say(
  `Set it up on the [Integrations](#integrations) page: paste an E2B API key.`,
  `
- You are the model: take a screenshot, look, then act. computer_start answers { id }; computer_screenshot (with \`dots\`: red dots where a click would land, to check), computer_act (a list of clicks, drags, scrolls, typing and keys, then the screen), computer_run (a shell command), computer_file, computer_pause, computer_resume, computer_stop.
- Coordinates are screen pixels (1280×800), as the screenshot shows them.
- A computer pauses itself 30 minutes after it starts or resumes; nothing is lost, and computer_resume brings it back as it was. A paused computer is kept 7 days unused, then deleted. Pause it when you stop using it; stop it (which destroys it) only when nothing on it is needed. A ctrl+click is { click: [x, y], hold: "ctrl" }. Unsafe (only when asked, as they cost money): computer_start, computer_resume.`,
)}`,
    },
    {
      key: 'slack',
      title: 'Slack',
      body: `Read only: the app never posts. It reads with a person's user token, one per workspace. ${say(
  `Paste a Slack message's link into an empty chat input, or write it in a note, and it is pulled in as a **slack_message**, shown as Slack shows it, with its thread. A **slack_channel** is a channel over a stretch of time.`,
  `A Slack link in a person's note becomes a **slack_message** item by itself; add one with add_items (its link, or channel and ts), or a **slack_channel** (a channel from a time).
- Reading: slack_workspaces, slack_channels, slack_message, slack_messages, slack_messages_around, slack_channel_history, slack_thread, slack_replies, slack_search.
- A message's files (screenshots, GIFs, logs): slack_files downloads them and says where, to open with Read (needs files:read).
- Writing: slack_post posts to a channel of the operator's own organisation, only when a person asked; a channel shared with another organisation, a DM or a group DM is refused, and every message starts with 🤖 (needs chat:write).`,
)}`,
    },
    {
      key: 'deepgram',
      title: 'Deepgram',
      body: say(
  "Speech to text for the chat input's record button: what you say is sent as you finish each sentence. It needs an API key from Deepgram's console.",
  "Speech to text for a person's record button in the chat input. Nothing for bots to call: a recording arrives as the person's comments.",
      ),
    },
  ]
  return { intro, sections }
}

function integrations(say: Say): string {
  const { intro, sections } = integrationGuide(say('human', 'agent') as Reader)
  return `${intro}\n\n${sections.map((x) => `## ${x.title}\n\n${x.body}`).join('\n\n')}\n`
}

function types(say: Say): string {
  return `${say(
  'This guide is part of step 2 on [Help](#home), *Read what you need*. It tells you about each type of item that you can find in a topic, or pinned beside it.',
  'This guide is part of step 2 of the paradigm, *Read what you need*. It tells you about each type of item that you can find in a topic, or pinned beside it.',
)}

## Items and their types

Everything in the app is an item, and every item has a type. What is the same for all of them: who made it and when, who owns it and who has it, its comments, notes and pins, and the views it can be seen in. What differs is what it holds, how it is shown, and what can be done to it.

## The types

- **topic**: what people write: something said (a comment), a thing to be done (a task: someone owns it), a note in a tree. It opens on its comments, unless its display says.
- **bot**: a Claude session with a name and instructions, working on what is assigned to it. It opens on its assignments.
- **script**: a bot without a model: JavaScript, run on what is assigned to it, or on a press. It opens on its comments.
- **user**: a person who signs in, by username. Things are assigned to people as to bots.
- **link**: a web page. A URL in a note becomes one, so the same page is one item wherever it is mentioned.
- **github_pr**: a GitHub pull request, from its link: its state, checks and comments.
- **file**: a file on this machine, shown whole: an image, text, a PDF, a Word document, or Typst compiled to its pages.
- **slack_message**: a Slack message, from its link, shown with its thread.
- **slack_channel**: a Slack channel over a stretch of time.
- **computer**: a desktop in the cloud that a bot drives, shown live.
- **widget**: content drawn live by its own code: markdown, or HTML that can call the functions it lists. item_types says how to write one.

A link, a pull request and a Slack message have their URL as their id. So a URL is an id wherever one is asked for (get_item, pin, assign, \`[url]()\` in text), even if nothing has pulled it in yet: the app shows it as the item it looks like.

There is no open or closed: an item is only who owns it and who has it, for every type, and no value changes that. A bot runs while someone owns it, and a script while the person signed in owns it (or a bot they own does); both are owned as they are made. A topic is a task while someone owns or has it.

## What can be done to each

Every type has the app's own actions (Drop, and the type's own), and then the scripts it owns: ${say(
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

// How to write a script, for whoever writes one with only the MCP tools: what is in scope, what the tools answer, where
// it keeps what it remembers, how to try it, and a whole script. The script item type's description (item_types) is the
// summary; this is the rest. Keep it in step with `runScript` (script.ts), `runScriptItem` (engine.ts) and run_script.
const SCRIPTS_GUIDE = `# Writing a script

A script is a bot without a model: JavaScript the app runs on the items assigned to it, or when a person presses it. item_types (type \`script\`) gives its params; this guide is how to write its \`source\`.

## What it is given

\`source\` is the body of an async function: it may \`await\` and \`return\`. In scope:

- **item**: the item it is run on, or null. \`{ id, type, title, values, owner, assignees, parentId }\`: \`values\` is everything set on it (its params, and what scripts set), \`owner\` and \`assignees\` are usernames or bot and script ids, \`parentId\` is where it sits.
- **focus**: when a person pressed it, the item on their screen, in the same shape; else null.
- **tools**: every MCP tool, as \`await tools.<name>({ ...args })\`, with the same arguments. Each answers as the tool does, parsed from JSON. A tool that fails throws, and so fails the run, unless caught.
- **mentions(topicId, who?)**: the comments in a topic that mention \`who\` (the script itself, if left out) as \`[id]()\` or \`[label](id)\`, the newest first: \`[{ id, by, at, text }]\`. \`by\` is who wrote it (a username, for a person), \`at\` when (ms), and \`text\` what follows the mention ("2d", say).
- **refs(itemId, type?)**: the items in an item's comments, of one type if given, in get_children's shape.
- **context**: \`{ id, name, now, trigger, runs }\` and the script's own values. \`id\` is the script's id, \`now\` an ISO time, \`trigger\` is \`"wake"\` (the loop ran it) or \`"press"\`, \`runs\` how many times it has run since the app started.

\`console.log\` is kept in the run's logs. There are no timers, no \`fetch\` and no \`Intl\`: it reaches outside only through tools. A run has 5s of CPU and 120s in all.

## What the tools answer

The ones scripts use most:

- **get_item**: \`{ item, values, pins, pinnedIn, ... }\`. \`values\` is the item's values, as \`item.values\` is.
- **get_children**: an array, oldest first, each \`{ id, type, params, createdBy, createdAt, parentId, owner, assignees, ... }\`. \`params\` is its values (a comment's \`params.text\`), \`createdBy\` who made it.
- **add_items**: \`{ ids }\`, the new items' ids, in order.
- **set_value**: \`"Set."\`. A value of null clears it.
- **assign**: \`{ assignees }\`, who has the item now.
- **set_owner**: \`{ owner }\`.
- **pin**, **move_item**: a sentence saying it is done.

Any other: try it with run_script and look.

## What it returns

All optional: \`{ messages: [{ item?, text }], assign: [{ item, to: [who] }] }\`, or nothing.

- Each message is added as a comment in \`item\`, or where the script sits if left out.
- Each assign sets who has \`item\` to exactly \`to\`: anyone else who has it is taken off. \`to: []\` takes everyone off; to keep it, put the script's own id (\`context.id\`) in \`to\`.
- Anything else is an error: the run fails, and says so in the chat where the script sits.

To act on other items, or in other ways, call the tools.

## What it remembers

It keeps nothing of its own between runs, and returns no state (a run that returns \`state\` fails). What it must remember about an item (when to wake it, who gave it, what it last saw) it sets on that item:

- \`await tools.set_value({ item_id: item.id, key: 'snooze_until', value })\`, under a key named for the script.
- Next run, it reads it back from \`item.values\`.
- When done with the item, it clears it (\`value: null\`).

## When it runs

- **On its own:** every minute, the app runs each script reached from the person signed in along \`owns\` links (owned by them, or by a bot they own), on the item assigned to it longest that it has not run on in its last \`cycle_minutes\` (30), or that was assigned to it again, or changed by someone else, since. One item a run. The app keeps track of what it has run on.
- **To wait:** keep the item assigned to the script and do nothing; it comes back every \`cycle_minutes\`. To stop, assign the item to someone else.
- **Pressed:** a script's card has a play button wherever it shows; it runs on the item the card is in, with the item on screen as \`focus\`. A script owned by a type (set_owner with \`"topic"\`, \`"bot"\`…) is a button in the right pane of every item of that type, and runs on that item.

## Trying it

run_script runs a source once, now, as a script: give \`item_id\` (its \`item\`), \`focus_id\` and \`script_id\` (whose mentions \`mentions\` finds). Its tool calls are real, so try it on a test topic; what it returns is answered, not acted on, so look at \`result\` to see what it would add and assign. Then add it as a script (add_items, type \`script\`, with \`name\` and \`source\`), and assign it a topic to watch it run: a failed run says why in its chat.

## A whole script: Snooze

Assign a topic to it, or @ it with how long ("[Snooze](id) 2d"). It sets when to wake on the topic, then, once that time has passed, gives the topic back to whoever snoozed it.

\`\`\`js
if (!item) return
const now = Date.parse(context.now)
const units = { m: 6e4, h: 36e5, d: 864e5, w: 6048e5 }
const parse = (text) => {
  const r = String(text ?? '').match(/(\\d+(?:\\.\\d+)?)\\s*([mhdw])/)
  return r ? Number(r[1]) * units[r[2]] : null
}
const until = item.values.snooze_until
if (!until) {
  // First run on it: find how long, remember till when and who asked, and keep holding it.
  const m = (await mentions(item.id))[0]
  const wake = now + (parse(m?.text) ?? 36e5)
  await tools.set_value({ item_id: item.id, key: 'snooze_until', value: wake })
  await tools.set_value({ item_id: item.id, key: 'snooze_by', value: m?.by ?? item.owner })
  return { messages: [{ item: item.id, text: 'Snoozed till ' + new Date(wake).toISOString().slice(0, 16) + ' UTC.' }] }
}
if (until > now) return // still asleep: it comes back every cycle_minutes
// Time's up: forget, and give it back.
const by = item.values.snooze_by
await tools.set_value({ item_id: item.id, key: 'snooze_until', value: null })
await tools.set_value({ item_id: item.id, key: 'snooze_by', value: null })
return { assign: [{ item: item.id, to: [by ?? item.owner] }] }
\`\`\`
`

/** What an agent connected over MCP is told: the server's instructions, and the `paradigm` action. */
export const PARADIGM = guide('home', 'agent')
