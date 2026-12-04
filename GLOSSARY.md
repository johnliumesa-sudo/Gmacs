# Gmacs

Gmacs is a friendly graphical face over a running Emacs daemon: it shows each buffer in a UI suited to what the buffer is, while Emacs remains the only place anything actually happens.

## Language

### What a buffer is shown as

**Kind**:
The shape of UI a buffer, or a part of one, is shown as: chat, outline, code, table, diff, chart or generic. Each Kind has exactly one renderer in the browser.
_Avoid_: Category (for this meaning), view type, node type

**Category**:
A beginner-facing group of buffers in the sidebar: AI Chats, Code, Version Control, and the rest. One Category can hold buffers of several Kinds, as Version Control holds both outlines and diffs.
_Avoid_: Group, section, Kind

**View model**:
Emacs's description of what a buffer means, sent to the browser for display. It describes meaning, never markup.
_Avoid_: Model (alone), HTML, render tree

**Node**:
One element of a view model, tied to the buffer position it came from.
_Avoid_: Element, widget, component

**Viewport**:
The slice of a buffer that a view model describes: the visible part plus a margin, never the whole buffer.
_Avoid_: Region (that is Emacs's selection), window, visible area

**Escape hatch**:
A node that carries raw markup instead of described meaning, for adapters whose content fits no Kind.
_Avoid_: Raw HTML node, custom node

### Turning buffers into view models

**Extractor**:
The piece that turns one buffer into a view model.
_Avoid_: Parser, formatter, converter

**Adapter**:
What a mode or package author ships so Gmacs understands their buffers: an Extractor plus its curated Actions.
_Avoid_: Plugin, integration, extension

**Probe**:
An Extractor's claim that it can handle a given buffer, made before any extraction happens.
_Avoid_: Detector, matcher, predicate

**Priority**:
How strongly an Extractor's claim outranks other claims; it decides who runs.
_Avoid_: Weight, rank, Confidence

**Confidence**:
How sure an Extractor is that its view model is right; it describes quality and decides nothing.
_Avoid_: Score, Priority, certainty

**Procedural cascade**:
The fallback Extractor that can describe any buffer, preferring structure the mode declared over structure it has to guess.
_Avoid_: Formatter, procedural layer, generic extractor, fallback

**Override**:
A person's explicit choice of Extractor for a buffer or mode, beating any Priority.
_Avoid_: Forced extractor, pin

### What a person can do

**Action**:
An Emacs command offered in the GUI with a plain-English label, its documentation and its keybinding.
_Avoid_: Button, command (alone), operation

**Gesture**:
Something a person does in the browser (click, drag, keystroke) that becomes exactly one Action.
_Avoid_: Event, interaction

**Action bar**:
The short, hand-picked set of Actions shown for a buffer.
_Avoid_: Toolbar, menu

**Command palette**:
The searchable list of every Action available in a buffer.
_Avoid_: M-x menu, launcher

**Beginner**:
The default level of detail, showing only curated, labelled, confirmable Actions.
_Avoid_: Simple mode, basic mode, Beginner mode (mode means something else in Emacs)

**Advanced**:
The level of detail that adds raw command names, the evaluator and the view-model inspector, and never removes or rearranges anything Beginner shows.
_Avoid_: Expert mode, power mode, Advanced mode

### Running Gmacs

**Daemon**:
One running Emacs process, identified by its server name.
_Avoid_: Emacs instance, server (alone)

**Session**:
One Daemon's running Gmacs: its address, its secret and its entry in the shared registry.
_Avoid_: Server, instance, connection

**Client**:
One browser tab connected to a Session.
_Avoid_: Session, connection, user

**Conversation**:
An exchange with an AI tool happening inside a buffer, made of turns.
_Avoid_: Session, chat session, thread

**Turn**:
One contribution to a Conversation by the user, the assistant, the system or a tool.
_Avoid_: Message, entry

**Layout**:
The arrangement of the GUI (open tabs, the primary view, splits), which is Gmacs's own and deliberately not the Daemon's window arrangement.
_Avoid_: Window configuration, workspace, frame

**Settings**:
A person's saved Gmacs preferences, kept apart from their own Emacs configuration.
_Avoid_: Config, customizations, init

**Export**:
Writing a buffer's content to a file in another format through Emacs, reported to the person by its path.
_Avoid_: Download, save as

### Checking Gmacs

**Invariant**:
One of three properties that blocks every merge when broken: Gmacs listens only on the local machine, never loses buffer content, and ships no external addresses.
_Avoid_: Rule, requirement, check

**Fixture**:
A recorded real buffer, kept so Extractors can be checked against it without the original mode running.
_Avoid_: Sample, snapshot, test data

**Golden**:
The hand-reviewed ideal view model for a Fixture, changed only by a deliberate human act.
_Avoid_: Expected output, snapshot, baseline

**Coverage**:
The share of Fixtures the Procedural cascade shows as something better than generic, with confidence.
_Avoid_: Test coverage, classification rate
