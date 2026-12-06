import "server-only";
import type { Pasto } from "./claude";
import { ingredientiNonAdatti, ingredientiDaVerificare, type Allergene } from "./allergeni-check";
import { ingredientiIncompatibiliConDieta, type RestrizioneDieta } from "./restrizioni-dieta";

// Catalogo di ricette pre-generate e pre-validate (vedi conversazione col
// founder, 6 dicembre 2026: eliminare le chiamate AI a ogni generazione
// settimanale, sostituendole con una SELEZIONE deterministica da un
// catalogo generato una tantum, non più da una generazione su misura ogni
// volta). Una ricetta qui è esattamente un `Pasto` (stessa forma di quelle
// generate dall'AI, così resta compatibile con validaGiorni/buildGroceryList
// senza bisogno di una conversione) più un id stabile e un tag di cucina
// per il ranking sulle preferenze.
export type RicettaCatalogo = Pasto & {
  id: string;
  cucina: string | null;
};

const TUTTI_ALLERGENI: Allergene[] = ["glutine", "frutta_a_guscio", "uova", "pesce_crostacei"];
const TUTTE_DIETE: RestrizioneDieta[] = ["lattosio", "vegetariano", "vegano"];

// Dal valore interno (Allergene/RestrizioneDieta) al valore ESATTO salvato
// in profiles.restrizioni (RESTRIZIONI_OPTIONS in opzioni-profilo.ts) — per
// poter confrontare direttamente con profilo.restrizioni, senza dover
// ripetere la mappa inversa a ogni chiamata.
const RESTRIZIONE_PER_ALLERGENE: Record<Allergene, string> = {
  glutine: "Glutine (celiachia)",
  frutta_a_guscio: "Frutta a guscio",
  uova: "Uova",
  pesce_crostacei: "Pesce/Crostacei",
};
const RESTRIZIONE_PER_DIETA: Record<RestrizioneDieta, string> = {
  lattosio: "Lattosio",
  vegetariano: "Vegetariano",
  vegano: "Vegano",
};

/**
 * Quali valori di `profilo.restrizioni` rendono questa lista di ingredienti
 * incompatibile — unione di "non adatto" E "da verificare" per ciascun
 * allergene (qui, a differenza di validaGiorni, non c'è un utente che può
 * poi leggere l'etichetta al supermercato: il catalogo o è sicuro per
 * quella restrizione o non lo è, nessuna via di mezzo) più le diete
 * (Lattosio/Vegetariano/Vegano) via restrizioni-dieta.ts. SEMPRE ricalcolata
 * dagli ingredienti reali, mai da un campo salvato a parte: stesso
 * principio di validaGiorni, una sola fonte di verità.
 */
export function restrizioniIncompatibili(ingredienti: { nome: string }[]): string[] {
  const nomi = ingredienti.map((i) => i.nome);
  const risultato = new Set<string>();

  for (const allergene of TUTTI_ALLERGENI) {
    const daSegnalare = [
      ...ingredientiNonAdatti(nomi, [allergene]),
      ...ingredientiDaVerificare(nomi, [allergene]),
    ];
    if (daSegnalare.length > 0) risultato.add(RESTRIZIONE_PER_ALLERGENE[allergene]);
  }
  for (const dieta of TUTTE_DIETE) {
    if (ingredientiIncompatibiliConDieta(nomi, [dieta]).length > 0) {
      risultato.add(RESTRIZIONE_PER_DIETA[dieta]);
    }
  }
  return [...risultato];
}

/** Costo base della ricetta (somma prezzo_stimato_eur), PRIMA della calibrazione supermercato/dispensa — quella si applica dopo, in buildGroceryList, come già per il percorso AI. */
export function costoBase(ricetta: RicettaCatalogo): number {
  return ricetta.ingredienti.reduce((tot, i) => tot + i.prezzo_stimato_eur, 0);
}

/** true se la ricetta NON confligge con nessuna delle restrizioni dichiarate dal profilo. */
export function compatibileConRestrizioni(ricetta: RicettaCatalogo, restrizioniProfilo: string[]): boolean {
  if (restrizioniProfilo.length === 0) return true;
  const incompatibili = restrizioniIncompatibili(ricetta.ingredienti);
  return !incompatibili.some((r) => restrizioniProfilo.includes(r));
}
