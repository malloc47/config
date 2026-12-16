// Claude Code-style chrome: its welcome header (the mascot, the model, the directory), the hint line
// under the prompt ("? for shortcuts", with the model and context use at the right), the "❯ " prompt,
// the ✻ spinner with the run's elapsed time and the tokens it has produced, "✻ Thinking…" for
// collapsed thinking, and a terminal title that says when pi is working ("✳ name · working").
//
// It rings the terminal's bell when something needs you: a run that took a while has finished, or
// another extension says so on the "attention" event channel (majordomo, when it asks for an
// approval). The bell crosses tmux and mosh, which marks the window and passes it to your terminal.
//
// "?" in an empty prompt opens the shortcuts under the prompt, in the footer's place, as in Claude
// Code; it's put away by "?" again, Esc, Enter, or any other key, and never touches the transcript.
// (/hotkeys prints the full list there.)
//
// The prompt editor takes Claude Code's backslash before Enter as a newline (editor.backslashNewline
// in the package's config.json), and submits a prompt another extension sends on the
// "editor-submit" channel as if you'd typed it: pi.events.emit("editor-submit", request) with
// request.text, and request.handled set true when it went.
//
// Other extensions take part without replacing any of it: the footer shows every ctx.ui.setStatus
// text, and the spinner's message shows the label last sent on the "working-label" event channel
// (pi.events.emit("working-label", "Searching Slack"); undefined clears it). A later setHeader
// replaces this header, and a later setTitle the title, which is how a desk session shows its own.

import { readFileSync } from "node:fs";
import { basename } from "node:path";

import { CustomEditor, type ExtensionAPI, type ExtensionContext, type KeybindingsManager, keyText, VERSION } from "@earendil-works/pi-coding-agent";
import { matchesKey, truncateToWidth, visibleWidth } from "@earendil-works/pi-tui";

import { contextGauge, formatTokens, shortCwd, streamedTokens, usageTotals } from "../lib/chrome.ts";
import { DEFAULTS as DRAFTS_DEFAULTS, configOf as draftsConfigOf } from "../lib/drafts.ts";
import { backslashBeforeCursor, DEFAULTS as EDITOR_DEFAULTS, configOf as editorConfigOf } from "../lib/editor.ts";
import { modelDetail, welcomeHeader } from "../lib/header.ts";
import { PROMPT, PROMPT_WIDTH, withPrompt } from "../lib/prompt.ts";
import { shortcutRows, shortcutsKey } from "../lib/shortcuts.ts";
import { pickVerb } from "../lib/verbs.ts";

const SPINNER = ["·", "✢", "✳", "✶", "✻", "✽", "✻", "✶", "✳", "✢"];
/** A run at least this long rings the bell when it finishes: long enough that you've looked away. */
const LONG_RUN_MS = 15_000;

/** The terminal's bell. It doesn't move the cursor, so it can't disturb pi's drawing. */
function bell(): void {
  process.stdout.write("\x07");
}
/** The spinner's word before a run has picked one. */
const FIRST_VERB = "Thinking";

/** Left and right text on one line, the right truncated first. */
function spread(left: string, right: string, width: number): string {
  const gap = width - visibleWidth(left) - visibleWidth(right);
  if (gap >= 2) return left + " ".repeat(gap) + right;
  const room = width - visibleWidth(left) - 2;
  if (room > 8) return `${left}  ${truncateToWidth(right, room, "…")}`;
  return truncateToWidth(left, width, "…");
}

/**
 * pi's editor with the "❯ " prompt, drawn in left padding it keeps for it, in the terminal's own
 * text color as Claude Code does (the border, which pi tints by thinking level, is the theme's). It
 * embeds the working status in its border as pi's own editor does; pi carries the text, callbacks,
 * padding, and autocomplete over to it.
 */
class PromptEditor extends CustomEditor {
  private readonly keyMap: KeybindingsManager;

  constructor(...[tui, theme, keybindings]: ConstructorParameters<typeof CustomEditor>) {
    super(tui, theme, keybindings, { paddingX: PROMPT_WIDTH, embedWorkingStatus: true });
    this.keyMap = keybindings;
    activeEditor = this;
  }

  handleInput(data: string): void {
    // "?" in an empty prompt opens the shortcuts under it, as in Claude Code; the next key puts them away.
    const panel = shortcutsKey(shortcutsOpen, {
      question: data === "?",
      escape: matchesKey(data, "escape"),
      enter: this.keyMap.matches(data, "tui.input.submit"),
      emptyPrompt: this.getText() === "" && !this.isShowingAutocomplete(),
    });
    if (panel.open !== shortcutsOpen) {
      shortcutsOpen = panel.open;
      redrawFooter?.();
    }
    if (panel.consumed) return;
    // A backslash right before the cursor makes Enter a newline, and goes away, as in Claude Code.
    if (backslashNewline && this.keyMap.matches(data, "tui.input.submit") && !this.isShowingAutocomplete() && backslashBeforeCursor(this.getLines(), this.getCursor())) {
      super.handleInput("\x7f");
      this.insertTextAtCursor("\n");
      return;
    }
    super.handleInput(data);
  }

  setPaddingX(padding: number): void {
    super.setPaddingX(Math.max(PROMPT_WIDTH, padding));
  }

  render(width: number): string[] {
    return withPrompt(super.render(width), `${PROMPT} `);
  }
}

/** The prompt editor pi shows now, for prompts other extensions submit. */
let activeEditor: PromptEditor | undefined;
let backslashNewline = true;
/** Whether the shortcuts are open under the prompt, and how the editor, which opens them, has the footer, which draws them, redrawn. */
let shortcutsOpen = false;
let redrawFooter: (() => void) | undefined;
/** The keys the package's other extensions put on the prompt, from its config.json, for the shortcuts. */
let ownKeys = { ...DRAFTS_DEFAULTS.keys, ...EDITOR_DEFAULTS.keys };

/** "ctrl+o to expand tool output": the key pi has the action on now, or nothing for an action with no key. */
function shortcut(action: Parameters<typeof keyText>[0], does: string): string | undefined {
  const key = keyText(action).replace(/\bescape\b/, "esc");
  return key ? `${key} ${does}` : undefined;
}

/** The shortcuts' columns: what you type to start something, what to do while working, and the keys. */
function shortcutColumns(): string[][] {
  const columns = [
    ["! for bash command", "!! bash, out of context", "/ for commands", "@ for file paths", "/hotkeys for every key"],
    [
      shortcut("app.interrupt", "to interrupt"),
      shortcut("app.clear", "to clear, twice to exit"),
      shortcut("app.tools.expand", "to expand tool output"),
      shortcut("app.thinking.toggle", "to show thinking"),
      "\\ then enter for a new line",
      shortcut("app.message.followUp", "to queue a message"),
    ],
    [
      shortcut("app.thinking.cycle", "to cycle thinking"),
      shortcut("app.model.select", "to switch model"),
      `${ownKeys.stash} to stash prompt`,
      `${ownKeys.browse} to browse stashes`,
      `${ownKeys.history} to search prompts`,
      `${ownKeys.clear} to clear prompt`,
      shortcut("app.editor.external", "to edit in $EDITOR"),
    ],
  ];
  return columns.map((items) => items.filter((item): item is string => item !== undefined));
}

function install(pi: ExtensionAPI, ctx: ExtensionContext): void {
  const home = process.env.HOME;

  ctx.ui.setHeader((_tui, theme) => ({
    render(width: number): string[] {
      const model = ctx.model;
      const thinking = model?.reasoning ? pi.getThinkingLevel() : undefined;
      const lines = welcomeHeader(
        { accent: (text) => theme.fg("accent", text), bold: (text) => theme.bold(text), muted: (text) => theme.fg("muted", text) },
        { name: "pi", version: VERSION.startsWith("v") ? VERSION : `v${VERSION}`, detail: modelDetail(model?.name || model?.id || "no model", thinking), cwd: shortCwd(ctx.cwd, home) },
        width,
      );
      return lines.map((line) => truncateToWidth(line, width, "…"));
    },
    invalidate() {},
  }));

  // Claude Code's hint line under the prompt: a dim "? for shortcuts" at the left, indented two
  // columns, where it has "auto mode on (shift+tab to cycle)" or the like. What pi has that Claude
  // Code doesn't goes at the right, where Claude Code puts its context notices: the model and how
  // hard it thinks, the session's name (a desk session's footer shows it), context use, and tokens
  // and cost. Every extension's status goes on a line of its own below, as a desk expects. With the
  // shortcuts open (the editor does that), they take the hint line's place, as in Claude Code.
  ctx.ui.setFooter((tui, theme, footerData) => {
    const unsubscribeBranch = footerData.onBranchChange(() => tui.requestRender());
    redrawFooter = () => tui.requestRender();
    shortcutsOpen = false;
    let cached: { entries: number; totals: ReturnType<typeof usageTotals> } | undefined;
    return {
      dispose() {
        unsubscribeBranch();
        redrawFooter = undefined;
        shortcutsOpen = false;
      },
      invalidate() {},
      render(width: number): string[] {
        const entries = ctx.sessionManager.getEntries();
        if (cached?.entries !== entries.length) cached = { entries: entries.length, totals: usageTotals(entries as never) };
        const { input, output, cost } = cached.totals;

        const model = ctx.model;
        const thinking = model?.reasoning ? pi.getThinkingLevel() : undefined;
        const who = [model?.id ?? "no model", thinking === "off" ? "thinking off" : thinking, pi.getSessionName()].filter(Boolean).join(" · ");

        const usage = ctx.getContextUsage();
        const gauge = contextGauge(usage?.percent ?? undefined);
        const gaugeText = theme.fg(gauge.tone === "ok" ? "muted" : gauge.tone, `${gauge.bar} ${gauge.label}`);
        const stats = [input || output ? `↑${formatTokens(input)} ↓${formatTokens(output)}` : "", cost ? `$${cost.toFixed(2)}` : ""].filter(Boolean).join(" ");
        const right = theme.fg("muted", `${who} · `) + gaugeText + (stats ? theme.fg("muted", ` · ${stats}`) : "");

        // Two columns in at each side, as Claude Code's hint line sits.
        const lines = shortcutsOpen
          ? shortcutRows(shortcutColumns(), width).map((row) => truncateToWidth(theme.fg("muted", row), width, "…"))
          : [`  ${spread(theme.fg("muted", "? for shortcuts"), right, Math.max(1, width - 4))}`];
        const statuses = [...footerData.getExtensionStatuses().entries()]
          .sort(([a], [b]) => a.localeCompare(b))
          .map(([, text]) => text.replace(/\s+/g, " ").trim())
          .filter(Boolean);
        if (statuses.length > 0) lines.push(truncateToWidth(`  ${statuses.join(theme.fg("muted", " · "))}`, width, "…"));
        return lines;
      },
    };
  });

  ctx.ui.setEditorComponent((tui, theme, keybindings) => new PromptEditor(tui, theme, keybindings));
  ctx.ui.setWorkingIndicator({ frames: SPINNER.map((frame) => ctx.ui.theme.fg("accent", frame)), intervalMs: 120 });
  ctx.ui.setHiddenThinkingLabel("✻ Thinking…");
  idleTitle(ctx);
}

/**
 * The idle title, "✻ <dir>". pi titles the terminal itself once a session's extensions are bound,
 * and again when the session's name changes, so it's set again just after pi's.
 */
function idleTitle(ctx: ExtensionContext): void {
  const title = `✻ ${basename(ctx.cwd)}`;
  ctx.ui.setTitle(title);
  for (const ms of [100, 1000]) {
    setTimeout(() => {
      try {
        ctx.ui.setTitle(title);
      } catch {
        // pi has replaced the session; its own session_start titles it.
      }
    }, ms).unref();
  }
}

export default function chrome(pi: ExtensionAPI): void {
  let label: string | undefined;
  let verb = FIRST_VERB;
  let started = 0;
  let timer: ReturnType<typeof setInterval> | undefined;
  let current: ExtensionContext | undefined;
  // The run's output tokens: the messages it has finished, and an estimate of the one streaming.
  let finished = 0;
  let streaming = 0;

  const message = () => {
    const seconds = Math.floor((Date.now() - started) / 1000);
    const elapsed = seconds < 60 ? `${seconds}s` : `${Math.floor(seconds / 60)}m ${seconds % 60}s`;
    const key = keyText("app.interrupt").replace(/\bescape\b/, "esc");
    const tokens = finished + streaming;
    const produced = tokens ? ` · ↓ ${formatTokens(tokens)} tokens` : "";
    current?.ui.setWorkingMessage(`${label ?? verb}… (${elapsed}${produced} · ${key} to interrupt)`);
  };
  const stop = () => {
    if (timer) clearInterval(timer);
    timer = undefined;
  };

  // A throw while loading would stop pi from starting, majordomo's desk included.
  try {
    try {
      const json: unknown = JSON.parse(readFileSync(new URL("../config.json", import.meta.url), "utf8"));
      const editor = editorConfigOf(json).config;
      backslashNewline = editor.backslashNewline;
      ownKeys = { ...draftsConfigOf(json).config.keys, ...editor.keys };
    } catch {
      // No config: the defaults. extensions/editor-keys.ts reports a bad one.
    }

    pi.events.on("editor-submit", (request) => {
      const r = request as { text?: unknown; handled?: boolean };
      if (typeof r.text !== "string" || !activeEditor?.onSubmit) return;
      // pi's own submit path: commands, steering a running turn, history.
      activeEditor.setText("");
      activeEditor.onSubmit(r.text);
      r.handled = true;
    });

    pi.events.on("working-label", (text) => {
      label = typeof text === "string" && text ? text : undefined;
      if (timer) message();
    });

    pi.on("session_start", (_event, ctx) => {
      if (ctx.mode !== "tui") return;
      current = ctx;
      try {
        install(pi, ctx);
      } catch (error) {
        ctx.ui.notify(`pi-personal: chrome is off: ${String(error)}`, "warning");
      }
    });

    pi.events.on("attention", () => {
      if (current) bell();
    });

    pi.on("agent_start", (_event, ctx) => {
      if (ctx.mode !== "tui") return;
      current = ctx;
      verb = pickVerb();
      started = Date.now();
      finished = 0;
      streaming = 0;
      stop();
      message();
      timer = setInterval(message, 1000);
      ctx.ui.setTitle(`✳ ${basename(ctx.cwd)} · working`);
    });

    pi.on("session_info_changed", (_event, ctx) => {
      if (ctx.mode === "tui") idleTitle(ctx);
    });

    pi.on("message_update", (event) => {
      const m = event.message as { role?: string; content?: unknown };
      if (m.role === "assistant") streaming = streamedTokens(m.content);
    });

    pi.on("message_end", (event) => {
      const m = event.message as { role?: string; content?: unknown; usage?: { output?: number } };
      if (m.role !== "assistant") return;
      finished += m.usage?.output || streamedTokens(m.content);
      streaming = 0;
    });

    pi.on("agent_end", (_event, ctx) => {
      stop();
      label = undefined;
      if (ctx.mode !== "tui") return;
      ctx.ui.setWorkingMessage();
      ctx.ui.setTitle(`✻ ${basename(ctx.cwd)}`);
      if (started && Date.now() - started >= LONG_RUN_MS) bell();
    });

    pi.on("session_shutdown", () => stop());
  } catch (error) {
    console.error(`pi-personal: chrome is off: ${String(error)}`);
  }
}
