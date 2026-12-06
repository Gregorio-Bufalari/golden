import "server-only";
import type { ProfiloPerPiano, Pasto } from "./claude";
import type { GiornoValidato, PastoValidato } from "./piano-validazione";
import { buildGroceryList, costoMarginaleAcquisto, type GroceryList, type ConsumoDispensa } from "./grocery";
import { calcolaNutrizionePasto } from "./nutrizione-crea";
import { type RicettaCatalogo, compatibileConRestrizioni } from "./catalogo-ricette";

// Alternativa deterministica a generaScenario (piano-scenario.ts): invece
// di generare un piano su misura con una chiamata AI, SELEZIONA 21 pasti
// da un catalogo di ricette pre-generate (vedi catalogo-ricette.ts) —
// zero chiamate AI, zero latenza di rete, costo per generazione nullo.
// Nota di scope (6 dicembre 2026): modulo nuovo, non ancora collegato a
// nessuna route — pensato per essere validato con un catalogo pilota
// (30-50 ricette) prima di sostituire generaScenario in produzione.
//
// Deliberatamente NON passa da validaGiorni/assicuraVarieta (la
// validazione esistente, vedi piano-validazione.ts): quel percorso, se
// trova un problema, lo risolve con una chiamata AI (regeneratePasto) —
// esattamente la dipendenza che questo modulo esiste per eliminare. La
// sicurezza allergeni qui si ottiene filtrando il catalogo a monte
// (compatibileConRestrizioni, ricalcolata dagli ingredienti reali ad ogni
// chiamata, mai da un tag salvato), e la varietà per costruzione (mai
// scelta la stessa ricetta due volte nella settimana, a meno che il
// catalogo non ne abbia abbastanza — vedi commento sotto). Se in futuro
// serve comunque una verifica indipendente prima di andare in produzione,
// va decisa con un fallback deterministico equivalente, non riusando
// regeneratePasto as-is.

const GIORNI_SETTIMANA = ["Lunedì", "Martedì", "Mercoledì", "Giovedì", "Venerdì", "Sabato", "Domenica"] as const;
const TIPI_PASTO: Pasto["tipo"][] = ["colazione", "pranzo", "cena"];

export type RisultatoSelezione = {
  giorni: GiornoValidato[];
  groceryList: GroceryList;
  consumiDispensa: ConsumoDispensa[];
  budgetSuperato: boolean;
};

export type OpzioniSelezione = {
  supermercato: string | null;
  dispensa?: Map<string, number>;
  fattoreCalibrazione?: number;
  // null = nessuno "steering" di costo (stesso significato di targetBudget
  // in generaScenario): sceglie senza puntare a un totale preciso.
  targetBudget?: number | null;
  // Nomi (minuscolo/trim) da NON riproporre, es. perché usati nelle
  // settimane recenti — stesso identico concetto di nomiRecentiDaEvitare
  // in piano-scenario.ts, qui applicato per filtrare il catalogo invece
  // che per un'istruzione nel prompt.
  nomiRecentiDaEvitare?: string[];
  // Un piatto preferito da includere comunque, scelto dal CHIAMANTE (non
  // da questa funzione — stesso contratto di generaScenario/favorito):
  // sostituisce il primo pasto dello stesso tipo nella selezione.
  favoritoDaIncludere?: Pasto | null;
  // Iniettabile per i test; di default Math.random.
  random?: () => number;
};

function chiaveNome(nome: string): string {
  return nome.trim().toLowerCase();
}

// Quanto di ogni ingrediente (per reparto__nome__unita, stessa chiave
// logica di buildGroceryList) è già "nel carrello" per questa settimana —
// condiviso tra le chiamate a selezionaPastiPerTipo per i 3 tipi di pasto
// (vedi selezionaScenario sotto), così un ingrediente usato sia a colazione
// che a cena non paga la confezione due volte nella stima. Esiste SOLO per
// guidare la scelta verso un costo reale plausibile: il totale autorevole
// resta quello di buildGroceryList a fine selezione, questo è solo un
// aiuto all'algoritmo per convergerci vicino.
type Carrello = Map<string, number>;

function chiaveCarrello(reparto: string, nome: string, unita: string): string {
  return `${reparto}__${nome.toLowerCase()}__${unita}`;
}

/**
 * Costo REALE (con arrotondamento a confezione, non la somma grezza dei
 * prezzo_stimato_eur) di aggiungere questa ricetta al carrello della
 * settimana così com'è finora — non il suo costo isolato. Un ingrediente
 * già presente per un'altra ricetta già scelta (stesso nome/reparto/unità)
 * costa meno o nulla in più se la confezione già "aperta" lo copre ancora;
 * un ingrediente mai visto in settimana paga l'intera confezione. Trovato
 * necessario dalla validazione col catalogo pilota (vedi HANDOFF.md): il
 * costo grezzo per ricetta usato prima convergeva bene su se stesso ma
 * divergeva di diverse volte dal totale reale, perché ignorava quali
 * ingredienti si sarebbero potuti condividere tra ricette della stessa
 * settimana.
 */
function costoMarginaleRicetta(ricetta: RicettaCatalogo, carrello: Carrello): number {
  return ricetta.ingredienti.reduce((tot, ing) => {
    const chiave = chiaveCarrello(ing.reparto, ing.nome, ing.unita);
    const giaNelCarrello = carrello.get(chiave) || 0;
    const prezzoPerUnita = ing.quantita > 0 ? ing.prezzo_stimato_eur / ing.quantita : ing.prezzo_stimato_eur;
    return tot + costoMarginaleAcquisto(ing.reparto, ing.nome, ing.unita, giaNelCarrello, ing.quantita, prezzoPerUnita);
  }, 0);
}

function commitCarrello(carrello: Carrello, ricetta: RicettaCatalogo): void {
  for (const ing of ricetta.ingredienti) {
    const chiave = chiaveCarrello(ing.reparto, ing.nome, ing.unita);
    carrello.set(chiave, (carrello.get(chiave) || 0) + ing.quantita);
  }
}

/**
 * Seleziona 7 ricette distinte (una per giorno) per UN tipo di pasto dal
 * pool eleggibile, puntando a un costo medio per pasto vicino a
 * `targetMedioPerPasto` (null = nessuno steering, solo varietà/ordine
 * casuale). Greedy, non un vero risolutore combinatorio: per ogni slot
 * sceglie, tra le ricette non ancora usate, quella il cui costo MARGINALE
 * (vedi costoMarginaleRicetta sopra — non il costo isolato) è più vicino al
 * budget "ideale" rimanente (budget residuo / slot rimanenti) — converge
 * verso il target ricalcolando il residuo a ogni scelta, senza bisogno di
 * esplorare tutte le combinazioni possibili. `carrello` è condiviso tra le
 * chiamate per i 3 tipi di pasto (vedi selezionaScenario), e viene
 * aggiornato (mutato) a ogni scelta.
 */
function selezionaPastiPerTipo(
  pool: RicettaCatalogo[],
  targetMedioPerPasto: number | null,
  random: () => number,
  carrello: Carrello,
): RicettaCatalogo[] {
  if (pool.length === 0) {
    throw new Error("Nessuna ricetta del catalogo è compatibile con questo profilo per questo tipo di pasto.");
  }

  const disponibili = [...pool].sort(() => random() - 0.5);
  const scelti: RicettaCatalogo[] = [];
  const usati = new Set<string>();
  let budgetResiduo = targetMedioPerPasto !== null ? targetMedioPerPasto * GIORNI_SETTIMANA.length : null;

  for (let slot = 0; slot < GIORNI_SETTIMANA.length; slot++) {
    const slotRimanenti = GIORNI_SETTIMANA.length - slot;
    let candidati = disponibili.filter((r) => !usati.has(chiaveNome(r.nome)));
    if (candidati.length === 0) {
      // Catalogo (pilota, piccolo) con meno ricette distinte di quante ne
      // servirebbero per una settimana intera senza ripetizioni: meglio
      // riproporre un piatto che bloccarsi — limite onesto di un catalogo
      // ancora piccolo, non del principio dell'algoritmo. Diventa raro man
      // mano che il catalogo cresce.
      candidati = disponibili;
    }

    let scelta: RicettaCatalogo;
    if (budgetResiduo === null) {
      scelta = candidati[Math.floor(random() * candidati.length)];
    } else {
      const idealePerSlot = budgetResiduo / slotRimanenti;
      scelta = candidati.reduce((migliore, r) =>
        Math.abs(costoMarginaleRicetta(r, carrello) - idealePerSlot) <
        Math.abs(costoMarginaleRicetta(migliore, carrello) - idealePerSlot)
          ? r
          : migliore,
      );
      budgetResiduo -= costoMarginaleRicetta(scelta, carrello);
    }

    commitCarrello(carrello, scelta);
    scelti.push(scelta);
    usati.add(chiaveNome(scelta.nome));
  }

  return scelti;
}

export function selezionaScenario(
  catalogo: RicettaCatalogo[],
  profilo: ProfiloPerPiano,
  opzioni: OpzioniSelezione,
): RisultatoSelezione {
  const {
    supermercato,
    dispensa = new Map(),
    fattoreCalibrazione = 1,
    targetBudget = null,
    nomiRecentiDaEvitare = [],
    favoritoDaIncludere = null,
    random = Math.random,
  } = opzioni;

  const recentiEsclusi = new Set(nomiRecentiDaEvitare.map(chiaveNome));
  const cucinePreferite = new Set((profilo.preferenze?.cucina || []).map((c) => c.toLowerCase()));

  const eleggibili = catalogo.filter((r) => {
    if (!compatibileConRestrizioni(r, profilo.restrizioni)) return false;
    if (profilo.tempo_max_cucina != null && r.tempo_preparazione_min > profilo.tempo_max_cucina) return false;
    if (recentiEsclusi.has(chiaveNome(r.nome))) return false;
    return true;
  });

  const porzioneTarget = targetBudget != null ? targetBudget / (GIORNI_SETTIMANA.length * TIPI_PASTO.length) : null;

  // Condiviso tra colazione/pranzo/cena (vedi costoMarginaleRicetta): un
  // ingrediente di dispensa comprato per la colazione di lunedì non paga
  // la confezione una seconda volta se lo ritrova la cena di martedì.
  const carrello: Carrello = new Map();
  const pastiPerTipo = {} as Record<Pasto["tipo"], RicettaCatalogo[]>;
  for (const tipo of TIPI_PASTO) {
    const poolBase = eleggibili.filter((r) => r.tipo === tipo);
    // Preferenza di cucina: filtro applicato solo se lascia abbastanza
    // scelta per riempire tutta la settimana — la sicurezza/le restrizioni
    // vengono sempre prima, la preferenza è un criterio morbido, mai un
    // blocco.
    const poolPreferito =
      cucinePreferite.size > 0
        ? poolBase.filter((r) => r.cucina && cucinePreferite.has(r.cucina.toLowerCase()))
        : poolBase;
    const pool = poolPreferito.length >= GIORNI_SETTIMANA.length ? poolPreferito : poolBase;
    pastiPerTipo[tipo] = selezionaPastiPerTipo(pool, porzioneTarget, random, carrello);
  }

  let giorni: GiornoValidato[] = GIORNI_SETTIMANA.map((nomeGiorno, i) => ({
    giorno: nomeGiorno,
    pasti: TIPI_PASTO.map((tipo): PastoValidato => {
      const r = pastiPerTipo[tipo][i];
      const { nutrizione, fonte } = calcolaNutrizionePasto(r.ingredienti, r.nutrizione);
      return {
        tipo: r.tipo,
        nome: r.nome,
        ingredienti: r.ingredienti,
        tempo_preparazione_min: r.tempo_preparazione_min,
        preparazione: r.preparazione,
        nutrizione,
        fonte_nutrizione: fonte,
      };
    }),
  }));

  if (favoritoDaIncludere) {
    let sostituito = false;
    giorni = giorni.map((g) => {
      if (sostituito) return g;
      const indice = g.pasti.findIndex((p) => p.tipo === favoritoDaIncludere.tipo);
      if (indice === -1) return g;
      sostituito = true;
      const { nutrizione, fonte } = calcolaNutrizionePasto(
        favoritoDaIncludere.ingredienti,
        favoritoDaIncludere.nutrizione,
      );
      const pasti = [...g.pasti];
      pasti[indice] = { ...favoritoDaIncludere, nutrizione, fonte_nutrizione: fonte };
      return { ...g, pasti };
    });
  }

  const { groceryList, consumiDispensa } = buildGroceryList(giorni, supermercato, dispensa, fattoreCalibrazione);

  return {
    giorni,
    groceryList,
    consumiDispensa,
    budgetSuperato: Boolean(targetBudget && groceryList.totale_stimato > targetBudget),
  };
}
