// Claude Code's welcome header, for pi: the mascot with the product and version, the model, and the
// working directory beside it, no box. Pure, so it's tested without pi; extensions/chrome.ts draws it.

/** Wraps text in a color, as pi's theme does. */
export type Paint = (text: string) => string;

/** The mascot's eyes: Claude Code draws its face over a black block in either terminal theme. */
const black = (text: string) => `\x1b[48;5;16m${text}\x1b[49m`;

/** The columns the mascot takes. */
export const MASCOT_WIDTH = 9;
/** Columns between the mascot and the text beside it. */
const GUTTER = "  ";
/** Below this many columns the text has too little room beside the mascot, so it's drawn alone. */
const NARROW = MASCOT_WIDTH + GUTTER.length + 24;

/** The mascot's three rows, each `MASCOT_WIDTH` columns, in `paint`'s color. */
export function mascot(paint: Paint): [string, string, string] {
  return [paint(` ▐${black("▛███▛█")} `), paint(`▝▜${black("█████")}█▀`), paint(" ▝▝   ▝▝ ")];
}

export type Welcome = {
  /** "pi". */
  name: string;
  version: string;
  /** The model, and how hard it thinks: "Claude Opus 5.5 with high thinking". */
  detail: string;
  cwd: string;
};

/**
 * The header's lines, a blank one after: the product and its version, the model, and the directory,
 * to the right of the mascot when there's room for both. pi spaces the header from the top of the
 * screen itself. Lines aren't cut to `width`; the caller does.
 */
export function welcomeHeader(style: { accent: Paint; bold: Paint; muted: Paint }, info: Welcome, width: number): string[] {
  const text = [`${style.bold(info.name)} ${style.muted(info.version)}`, style.muted(info.detail), style.muted(info.cwd)];
  if (width < NARROW) return [...text, ""];
  return [...mascot(style.accent).map((row, i) => row + GUTTER + text[i]), ""];
}

/** The model line: "Claude Opus 5.5 with high thinking", or just the model where it doesn't think. */
export function modelDetail(model: string, thinking: string | undefined): string {
  if (!thinking) return model;
  return thinking === "off" ? `${model} with thinking off` : `${model} with ${thinking} thinking`;
}
