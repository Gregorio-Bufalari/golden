// Controllo deterministico per parola chiave per le 3 restrizioni
// selezionabili in onboarding che NON hanno ancora un controllo in
// allergeni-check.ts (Lattosio, Vegetariano, Vegano — vedi il commento su
// ALLERGENE_PER_RESTRIZIONE lì). Stesso identico principio: liste statiche
// curate a mano (MVP), riconoscimento per parola chiave nel nome
// dell'ingrediente, non un campo dichiarato a parte. Stesso limite onesto:
// non legge etichette reali, può mancare qualche caso — qui però le "poste
// in gioco" sono più basse che per un allergene (un piatto vegetariano
// sbagliato è un disagio, non un rischio per la salute), quindi un'unica
// lista "incompatibile" basta, senza la sfumatura "da verificare" di
// allergeni-check.ts.
//
// Pensato principalmente per taggare il catalogo di ricette statiche (vedi
// catalogo-ricette.ts): a differenza del percorso AI, qui le ricette non
// vengono generate su misura per il profilo, quindi serve un modo
// deterministico per escludere dal catalogo filtrato quelle incompatibili.

export type RestrizioneDieta = "lattosio" | "vegetariano" | "vegano";

// Carne e pesce: un piatto vegetariano non può contenerne nessuno. Riusa
// concettualmente le stesse categorie di pesce_crostacei in
// allergeni-check.ts (qui duplicate, non importate: sono liste curate
// indipendentemente, con scopo diverso — lì "rischio allergene", qui
// "non è carne/pesce").
const CARNE_E_PESCE = [
  "pollo",
  "tacchino",
  "manzo",
  "vitello",
  "maiale",
  "agnello",
  "coniglio",
  "prosciutto",
  "salame",
  "pancetta",
  "bresaola",
  "speck",
  "wurstel",
  "salsiccia",
  "mortadella",
  "pesce",
  "salmone",
  "tonno",
  "merluzzo",
  "nasello",
  "branzino",
  "orata",
  "trota",
  "acciuga",
  "alice",
  "sgombro",
  "gambero",
  "gamberetto",
  "gamberi",
  "scampo",
  "scampi",
  "aragosta",
  "astice",
  "granchio",
  "cozza",
  "cozze",
  "vongola",
  "vongole",
  "calamaro",
  "calamari",
  "polpo",
  "seppia",
  "seppie",
  "totano",
  "brodo di carne",
  "brodo di pesce",
];

const LATTICINI = [
  "latte",
  "formaggio",
  "mozzarella",
  "parmigiano",
  "grana",
  "pecorino",
  "ricotta",
  "burro",
  "panna",
  "yogurt",
  "besciamella",
  "mascarpone",
  "stracchino",
  "gorgonzola",
  "philadelphia",
  "crescenza",
];

const VEGETARIANO = CARNE_E_PESCE;
const VEGANO = [...VEGETARIANO, ...LATTICINI, "uovo", "uova", "miele", "maionese"];

const KEYWORD_DIETA: Record<RestrizioneDieta, string[]> = {
  lattosio: LATTICINI,
  vegetariano: VEGETARIANO,
  vegano: VEGANO,
};

/** Ingredienti incompatibili con almeno una delle diete indicate. */
export function ingredientiIncompatibiliConDieta(ingredienti: string[], diete: RestrizioneDieta[]): string[] {
  if (diete.length === 0) return [];
  return ingredienti.filter((i) => {
    const lower = i.toLowerCase();
    return diete.some((d) => KEYWORD_DIETA[d].some((k) => lower.includes(k)));
  });
}
