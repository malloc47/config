// The words Claude Code's spinner picks from, one a turn ("✻ Pondering… (12s)"), as of v2.1.346.
// Pure data, so tests can check its shape; extensions/chrome.ts picks from it.

export const SPINNER_VERBS: readonly string[] = [
  "Osmosing", "Marinating", "Transfiguring", "Mulling", "Roosting", "Determining", "Scampering",
  "Contemplating", "Tinkering", "Calculating", "Envisioning", "Caramelizing", "Crunching",
  "Herding", "Actualizing", "Newspapering", "Undulating", "Whatchamacalliting", "Spelunking",
  "Metamorphosing", "Booping", "Beboppin'", "Gesticulating", "Polishing", "Precipitating",
  "Kerfuffling", "Burrowing", "Nucleating", "Brewing", "Prestidigitating", "Wandering",
  "Accomplishing", "Vibing", "Enchanting", "Boondoggling", "Whisking", "Gallivanting",
  "Hyperspacing", "Hatching", "Photosynthesizing", "Cerebrating", "Boogieing",
  "Pondering", "Considering", "Topsy-turvying", "Swooping", "Fermenting", "Zesting", "Incubating",
  "Cultivating", "Meandering", "Perambulating", "Philosophizing", "Cascading", "Concocting",
  "Hullaballooing", "Deciphering", "Dilly-dallying", "Perusing", "Slithering", "Pouncing",
  "Galloping", "Symbioting", "Generating", "Ebbing", "Garnishing", "Shimmying", "Fiddle-faddling",
  "Reticulating", "Honking", "Frosting", "Tempering", "Inferring", "Sprouting", "Smooshing",
  "Doodling", "Whirring", "Synthesizing", "Drizzling", "Ideating", "Noodling", "Thundering",
  "Cooking", "Discombobulating", "Effecting", "Bloviating", "Puzzling", "Waddling", "Sock-hopping",
  "Quantumizing", "Proofing", "Seasoning", "Composing", "Catapulting", "Wrangling", "Leavening",
  "Baking", "Architecting", "Mustering", "Befuddling", "Stewing", "Churning", "Embellishing",
  "Ruminating", "Gitifying", "Puttering", "Scurrying", "Orbiting", "Whirlpooling", "Transmuting",
  "Lollygagging", "Fluttering", "Frolicking", "Infusing", "Shenaniganing", "Razzmatazzing",
  "Nebulizing", "Spinning", "Flibbertigibbeting", "Blanching", "Schlepping", "Misting", "Bunning",
  "Sketching", "Manifesting", "Beaming", "Imagining", "Sublimating", "Julienning", "Onioning",
  "Jitterbugging", "Pollinating", "Crafting", "Twisting", "Levitating", "Unfurling", "Harmonizing",
  "Improvising", "Tomfoolering", "Crystallizing", "Pontificating", "Wibbling", "Bootstrapping",
  "Cogitating", "Grooving", "Orchestrating", "Percolating", "Gusting", "Ionizing", "Actioning",
  "Kneading", "Flummoxing", "Unraveling", "Razzle-dazzling", "Zigzagging", "Forming",
  "Recombobulating", "Germinating", "Swirling", "Channeling", "Forging", "Combobulating",
  "Skedaddling", "Warping", "Finagling", "Elucidating", "Billowing", "Deliberating", "Simmering",
  "Moseying", "Moonwalking", "Choreographing", "Flambéing", "Sautéing",
];

/** A verb for a turn; `random` is Math.random's range, [0, 1). */
export function pickVerb(random: number = Math.random()): string {
  return SPINNER_VERBS[Math.min(SPINNER_VERBS.length - 1, Math.floor(random * SPINNER_VERBS.length))];
}
