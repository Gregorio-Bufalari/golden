import "server-only";
import Anthropic from "@anthropic-ai/sdk";
import { z } from "zod";
import { zodOutputFormat } from "@anthropic-ai/sdk/helpers/zod";
import { istruzioneStagionalita } from "./stagionalita";
import { istruzioneDispensa } from "./dispensa";
import { calcolaCostoUsd, type UsageChiamataAI } from "./costo-ai";

// Sonnet invece di Opus: elencare pasti/ingredienti/prezzi non richiede un
// ragionamento complesso, e Sonnet genera molto più velocemente — importante
// per restare entro i tempi di esecuzione di una funzione serverless. La
// sicurezza su celiachia/allergeni non dipende dal modello: resta garantita
// dal controllo statico in allergeni-check.ts, applicato comunque dopo la
// generazione.
const MODEL = process.env.ANTHROPIC_MODEL || "claude-sonnet-5-5";

// Le 3 chiamate che generano/riscrivono il piano COMPLETO (21 pasti:
// generateMealPlan, modificaPiano, adattaBudget) usano client.messages.stream
// (mai .parse) proprio per poter usare questo valore alto in sicurezza — vedi
// commento in generateMealPlan per il perché. 64000 è il valore che Anthropic
// raccomanda di default per richieste in streaming.
const MAX_TOKENS_PIANO_COMPLETO = 64000;

const client = new Anthropic();

export const REPARTI = [
  "Frutta e verdura",
  "Carne e pesce",
  "Latticini e uova",
  "Pane e cereali",
  "Dispensa",
  "Surgelati",
  "Altro",
] as const;

const IngredienteSchema = z.object({
  nome: z.string(),
  quantita: z.number(),
  unita: z.enum(["g", "kg", "ml", "l", "pz", "confezione"]),
  reparto: z.enum(REPARTI),
  prezzo_stimato_eur: z.number(),
});

const NutrizioneSchema = z.object({
  calorie: z.number(),
  proteine_g: z.number(),
  carboidrati_g: z.number(),
  grassi_g: z.number(),
  fibre_g: z.number(),
});

const PastoSchema = z.object({
  tipo: z.enum(["colazione", "pranzo", "cena"]),
  nome: z.string(),
  ingredienti: z.array(IngredienteSchema),
  tempo_preparazione_min: z.number(),
  nutrizione: NutrizioneSchema,
  preparazione: z.array(z.string()),
});

const GiornoSchema = z.object({
  giorno: z.enum([
    "Lunedì",
    "Martedì",
    "Mercoledì",
    "Giovedì",
    "Venerdì",
    "Sabato",
    "Domenica",
  ]),
  pasti: z.array(PastoSchema).length(3),
});

// Esportato (non solo il tipo inferito) perché /api/piano/conferma lo
// riusa per validare la forma di uno scenario "echeggiato" dal client
// prima di fidarsene — l'utente lo ha solo scelto tra quelli generati, non
// modificato, ma è comunque la prima volta che un piano arriva dal client
// invece che da Claude.
export const MealPlanSchema = z.object({
  giorni: z.array(GiornoSchema).length(7),
});

export type Ingrediente = z.infer<typeof IngredienteSchema>;
export type Nutrizione = z.infer<typeof NutrizioneSchema>;
export type Pasto = z.infer<typeof PastoSchema>;
export type Giorno = z.infer<typeof GiornoSchema>;
export type MealPlan = z.infer<typeof MealPlanSchema>;

// Target nutrizionali per singolo pasto, impostati esplicitamente
// dall'utente in Profilo — diversi dal confronto LARN (automatico, dai
// dati biometrici, solo informativo): questi sono un vincolo che entra nel
// prompt di generazione. Tutti i campi opzionali: solo quelli impostati
// vengono passati come vincolo.
export type ObiettiviNutrizionaliPerPasto = {
  calorie_min: number | null;
  calorie_max: number | null;
  proteine_min_g: number | null;
  carboidrati_max_g: number | null;
  grassi_max_g: number | null;
};

export type ProfiloPerPiano = {
  restrizioni: string[];
  obiettivo: string | null;
  preferenze: { cucina?: string[]; graditi?: string; non_graditi?: string } | null;
  tempo_max_cucina: number | null;
  household_size: number | null;
  budget_settimanale: number | null;
  obiettivi_nutrizionali?: ObiettiviNutrizionaliPerPasto | null;
};

const NOTA_COSTO_CONFEZIONI =
  "Attenzione a come si traduce in costo reale: al supermercato si compra una confezione INTERA per ogni " +
  "ingrediente distinto, anche se in ricetta ne servono pochi grammi (es. anche solo 5g di cumino richiedono " +
  "comunque di comprare l'intero barattolo di spezie). Quindi più ingredienti diversi e specifici introduci " +
  "nella settimana, più sale il costo reale, indipendentemente dalle quantità per ricetta. La leva più efficace " +
  "per restare nel budget è RIUSARE le stesse spezie/condimenti/ingredienti di base in PIÙ RICETTE DIVERSE tra " +
  "loro (es. lo stesso pollo o lo stesso riso base, cucinati in modi diversi in pasti diversi) invece di " +
  "introdurre un ingrediente nuovo ogni volta, oltre a scegliere ingredienti più economici. Questo NON significa " +
  "proporre lo stesso piatto più volte: il piatto (nome, preparazione, combinazione) deve restare distinto da " +
  "pasto a pasto, è l'ingrediente di base che si ripete tra ricette diverse.";

const ISTRUZIONE_VARIETA =
  "Varietà (vincolo rigido quanto le restrizioni e il budget, mai sacrificabile per risparmiare o ridurre gli " +
  "sprechi): i 21 pasti della settimana devono essere 21 ricette DISTINTE, mai lo stesso piatto ripetuto due " +
  "volte (stesso nome o stessa combinazione con solo variazioni cosmetiche). Varia proteine, tipo di cottura, " +
  "cucina ed elaborazione dei piatti durante la settimana. Se l'obiettivo è ridurre gli sprechi o il costo, " +
  "ottienilo riusando gli stessi ingredienti di base in ricette diverse (vedi sopra), MAI riducendo il numero di " +
  "ricette distinte o ripetendo un piatto già usato in un altro giorno.";

// Criterio di scelta aggiuntivo, non un vincolo: entra in gioco solo
// quando più combinazioni di ricette sono già altrettanto valide secondo
// le priorità sopra (restrizioni, budget, obiettivo/preferenze/tempo,
// varietà) — tra quelle, premia il batch cooking.
const ISTRUZIONE_BATCH_COOKING =
  "Criterio aggiuntivo, da applicare solo a parità delle priorità sopra (mai sopra restrizioni, budget, " +
  "obiettivo, preferenze o varietà): quando più combinazioni di ricette sono altrettanto valide, preferisci " +
  "quelle che permettono il batch cooking — condividere lo stesso ingrediente principale (una proteina o un " +
  "altro ingrediente centrale della ricetta, es. lo stesso taglio di pollo, lo stesso pesce, gli stessi legumi) " +
  "tra due o più ricette DIVERSE della settimana, così da comprarne una quantità maggiore in un'unica volta " +
  "invece di tante quantità piccole di ingredienti diversi — riduce sia il costo reale (meno confezioni aperte " +
  "e sprecate in parte) sia lo spreco alimentare. Le ricette restano comunque distinte tra loro (vedi varietà " +
  "sopra): cambia la preparazione o il resto del piatto, non l'ingrediente principale condiviso.";

type TipoPasto = "colazione" | "pranzo" | "cena";

// Il valore che l'utente imposta in Profilo si applicava finora identico a
// pranzo E cena (2 pasti) — rappresenta quindi implicitamente metà di un
// "totale giornaliero" (valore × 2). Con la colazione, ridistribuiamo
// quello stesso totale sui 3 pasti con queste percentuali, così il target
// giornaliero complessivo resta invariato rispetto a prima — nessuna
// "proteina gratis" solo perché si aggiunge un pasto. Criterio scelto (non
// richiesto esplicitamente dall'utente, valore ragionevole di default):
// colazione più leggera, cena il pasto principale.
const FRAZIONE_OBIETTIVO_PER_PASTO: Record<TipoPasto, number> = {
  colazione: 0.25,
  pranzo: 0.35,
  cena: 0.4,
};

function scalaObiettivi(
  obiettivi: ObiettiviNutrizionaliPerPasto,
  frazione: number,
): ObiettiviNutrizionaliPerPasto {
  const scala = (v: number | null) => (v == null ? null : Math.round(v * 2 * frazione));
  return {
    calorie_min: scala(obiettivi.calorie_min),
    calorie_max: scala(obiettivi.calorie_max),
    proteine_min_g: scala(obiettivi.proteine_min_g),
    carboidrati_max_g: scala(obiettivi.carboidrati_max_g),
    grassi_max_g: scala(obiettivi.grassi_max_g),
  };
}

function formattaObiettivi(obiettivi: ObiettiviNutrizionaliPerPasto): string {
  const parti: string[] = [];
  if (obiettivi.calorie_min != null) parti.push(`almeno ${obiettivi.calorie_min} kcal`);
  if (obiettivi.calorie_max != null) parti.push(`al massimo ${obiettivi.calorie_max} kcal`);
  if (obiettivi.proteine_min_g != null) parti.push(`almeno ${obiettivi.proteine_min_g}g di proteine`);
  if (obiettivi.carboidrati_max_g != null) parti.push(`al massimo ${obiettivi.carboidrati_max_g}g di carboidrati`);
  if (obiettivi.grassi_max_g != null) parti.push(`al massimo ${obiettivi.grassi_max_g}g di grassi`);
  return parti.length > 0 ? parti.join(", ") : "non specificati";
}

/**
 * Testo degli obiettivi nutrizionali per il prompt. Se `tipoPasto` è dato
 * (regeneratePasto, che rigenera UN pasto di tipo noto), restituisce il
 * target già scalato per quel pasto. Altrimenti (generateMealPlan/
 * modificaPiano/adattaBudget, che gestiscono l'intero piano con tutti e 3 i
 * tipi insieme in una sola chiamata) elenca il target per ciascuno dei 3
 * tipi, così l'AI sa come ripartirli in un'unica generazione multi-pasto.
 */
function obiettiviNutrizionaliTesto(
  obiettivi: ObiettiviNutrizionaliPerPasto | null | undefined,
  tipoPasto?: TipoPasto,
): string {
  if (!obiettivi) return "non specificati";

  if (tipoPasto) {
    return formattaObiettivi(scalaObiettivi(obiettivi, FRAZIONE_OBIETTIVO_PER_PASTO[tipoPasto]));
  }

  return (
    `colazione (circa 25% del target giornaliero): ${formattaObiettivi(scalaObiettivi(obiettivi, FRAZIONE_OBIETTIVO_PER_PASTO.colazione))}; ` +
    `pranzo (circa 35%): ${formattaObiettivi(scalaObiettivi(obiettivi, FRAZIONE_OBIETTIVO_PER_PASTO.pranzo))}; ` +
    `cena (circa 40%): ${formattaObiettivi(scalaObiettivi(obiettivi, FRAZIONE_OBIETTIVO_PER_PASTO.cena))}`
  );
}

function obiettivoConNota(obiettivo: string | null): string {
  if (!obiettivo) return "non specificato";
  // .includes (non ===): dall'Onboarding l'utente può selezionare più
  // obiettivi insieme, uniti in un'unica stringa (es. "Mangiare meglio,
  // Ridurre gli sprechi") — la nota resta comunque necessaria in quel caso.
  if (obiettivo.includes("Ridurre gli sprechi")) {
    // Senza questa precisazione l'AI tende a interpretare "ridurre gli
    // sprechi" come "comprare meno ingredienti diversi", collassando le
    // ricette su pochissimi piatti ripetuti — esattamente l'effetto
    // opposto a quello voluto: lo spreco si riduce usando bene quello che
    // si compra, non riducendo la varietà dei pasti.
    return (
      `${obiettivo} (significa: non far avanzare ingredienti inutilizzati e usare bene le confezioni intere ` +
      "comprate, RIUSANDO gli stessi ingredienti di base in ricette diverse — non significa ridurre il numero " +
      "di ricette distinte o ripetere gli stessi piatti)"
    );
  }
  return obiettivo;
}

function buildContestoProfilo(profilo: ProfiloPerPiano, tipoPasto?: TipoPasto): string {
  const righe = [
    `Restrizioni alimentari (vincolo rigido, da rispettare SEMPRE senza eccezioni): ${
      profilo.restrizioni.length > 0 ? profilo.restrizioni.join(", ") : "nessuna"
    }`,
    `Obiettivo: ${obiettivoConNota(profilo.obiettivo)}`,
    `Obiettivi nutrizionali per pasto (vincolo aggiuntivo, stessa priorità dell'obiettivo generale — sempre ` +
      `sotto restrizioni alimentari e budget, da rispettare quando possibile senza violarli): ` +
      obiettiviNutrizionaliTesto(profilo.obiettivi_nutrizionali, tipoPasto),
    `Cucina preferita: ${profilo.preferenze?.cucina?.join(", ") || "qualsiasi"}`,
    `Alimenti graditi: ${profilo.preferenze?.graditi || "nessuna preferenza specifica"}`,
    `Alimenti non graditi (da evitare): ${profilo.preferenze?.non_graditi || "nessuno"}`,
    `Tempo massimo di preparazione per pasto: ${profilo.tempo_max_cucina || 30} minuti`,
    `Numero di persone per cui cucinare: ${profilo.household_size || 1}`,
    `Budget settimanale per la spesa: ${
      profilo.budget_settimanale
        ? `€${profilo.budget_settimanale} (vincolo rigido: il totale stimato della spesa, somma di tutti i prezzo_stimato_eur, NON deve superarlo). ${NOTA_COSTO_CONFEZIONI}`
        : "non specificato"
    }`,
  ];
  return righe.join("\n");
}

const ISTRUZIONI_INGREDIENTI =
  "Per ogni ingrediente indica: nome (semplice, in italiano), quantità (numero) e unità " +
  '("g", "kg", "ml", "l", "pz" per i pezzi interi come uova o confezioni standard, "confezione" per prodotti confezionati), ' +
  "scalata per il numero di persone indicato. Indica anche il reparto del supermercato a cui appartiene " +
  `(uno tra: ${REPARTI.join(", ")}). ` +
  "Indica infine prezzo_stimato_eur: il prezzo realistico in euro per QUELLA quantità specifica di QUEL " +
  "preciso ingrediente, basato sui prezzi medi reali dei supermercati italiani (fascia media, es. Conad/Coop) — " +
  "non un prezzo medio di reparto. Ogni ingrediente ha un prezzo diverso: es. 150g di merluzzo e 150g di piselli " +
  "surgelati NON costano uguale anche se stanno entrambi nei surgelati; il salmone costa più del pollo; il parmigiano " +
  "più della mozzarella. Stima con buon senso in base al tipo di prodotto specifico, fresco o surgelato, standard o pregiato.";

const ISTRUZIONI_NUTRIZIONE =
  "Per ogni pasto (non per singolo ingrediente) indica anche il campo nutrizione: calorie totali del piatto (kcal), " +
  "proteine_g, carboidrati_g, grassi_g e fibre_g (grammi), per la porzione così come preparata (per persona, non per l'intera pentola). " +
  "Sono valori stimati con buon senso nutrizionale, non da un database ufficiale — va bene un'approssimazione ragionevole.";

const ISTRUZIONI_PREPARAZIONE =
  "Per ogni pasto indica anche il campo preparazione: un array di 3-6 passaggi brevi e chiari, in italiano, " +
  "che spiegano come cucinare il piatto dall'inizio alla fine, scritti per chi ha poca esperienza in cucina.";

const ISTRUZIONI_COLAZIONE =
  "Per il pasto di tipo 'colazione': proponi piatti tipici da colazione, non una variante ridotta di pranzo o " +
  "cena — es. yogurt con frutta e cereali, pane/fette biscottate con marmellata o miele, uova, frutta fresca, " +
  "a seconda delle preferenze e restrizioni del profilo. Più leggera di pranzo e cena, coerente con il target " +
  "nutrizionale indicato per quel pasto.";

/**
 * Unisce i moduli di istruzioni applicabili a una chiamata, saltando quelli
 * assenti (una istruzioneX() condizionale che ha restituito ""). Ogni funzione sotto
 * dichiara qui la propria lista di moduli in modo esplicito, invece di
 * concatenarli a mano con `+` — così si vede a colpo d'occhio cosa sa
 * ciascuna chiamata, e un nuovo modulo si aggiunge a chi serve senza
 * toccare le altre tre funzioni che non lo usano. Nessun cambio nel
 * meccanismo della chiamata: resta una singola richiesta con output
 * strutturato, questo compone solo il testo del system prompt.
 *
 * Moduli usati da ciascuna funzione, oggi:
 *   generateMealPlan — varietà, batch cooking, colazione, ingredienti,
 *     nutrizione, preparazione, dispensa, stagionalità
 *   modificaPiano     — varietà, colazione, ingredienti, nutrizione, preparazione,
 *     dispensa, stagionalità
 *   adattaBudget      — nota costo confezioni, varietà, batch cooking, colazione,
 *     ingredienti, nutrizione, preparazione, dispensa, stagionalità
 *   regeneratePasto   — colazione, ingredienti, nutrizione, preparazione, dispensa,
 *     stagionalità (la varietà qui è gestita per-chiamata da nomiDaEvitare,
 *     più precisa del modulo generale)
 */
function componiIstruzioni(moduli: (string | null | undefined)[]): string {
  return moduli.filter((m): m is string => Boolean(m)).join(" ");
}

export async function generateMealPlan(
  profilo: ProfiloPerPiano,
  dispensa: Map<string, number> = new Map(),
): Promise<MealPlan> {
  // client.messages.stream (non .parse) per poter usare MAX_TOKENS_PIANO_COMPLETO
  // in sicurezza: con colazione+pranzo+cena (21 pasti) il modello può
  // esaurire l'intero max_tokens nel solo "pensiero" interno (thinking,
  // condiviso con max_tokens su Sonnet 5.5, nessun tetto separato
  // possibile) prima di scrivere il piano — osservato dal vivo (stop_reason
  // "max_tokens", tutto il budget consumato in thinking, zero output). Una
  // chiamata non-streaming è limitata a max_tokens ~21333 dall'SDK stesso
  // (oltre quella soglia rifiuta esplicitamente e impone lo streaming), un
  // margine che si è rivelato ancora insufficiente in alcuni casi (stesso
  // sintomo, piano troncato a metà invece che vuoto). .finalMessage() ha
  // la stessa forma del risultato di .parse() (incluso parsed_output).
  const response = await client.messages.stream({
    model: MODEL,
    max_tokens: MAX_TOKENS_PIANO_COMPLETO,
    system:
      "Sei un assistente che genera piani settimanali di pasti (colazione, pranzo e cena, 7 giorni) in italiano. " +
      "Le restrizioni alimentari sono un vincolo rigido e non negoziabile: non includere MAI, nemmeno in tracce dichiarate, un ingrediente incompatibile con le restrizioni indicate. " +
      "Se è indicato un budget settimanale, è anch'esso un vincolo rigido: il totale stimato della spesa (somma di tutti i prezzo_stimato_eur dell'intero piano) non deve superarlo. " +
      "Rispetta anche l'obiettivo generale e gli eventuali obiettivi nutrizionali per pasto (stessa priorità " +
      "dell'obiettivo, mai sopra restrizioni o budget), poi preferenze e tempo di preparazione, in questo ordine " +
      "di priorità, scegliendo ingredienti e porzioni che permettano di rientrare nel budget. " +
      componiIstruzioni([
        ISTRUZIONE_VARIETA,
        ISTRUZIONE_BATCH_COOKING,
        ISTRUZIONI_COLAZIONE,
        ISTRUZIONI_INGREDIENTI,
        ISTRUZIONI_NUTRIZIONE,
        ISTRUZIONI_PREPARAZIONE,
        istruzioneDispensa(dispensa),
        istruzioneStagionalita(),
      ]),
    messages: [
      {
        role: "user",
        content: `Genera il piano settimanale (colazione, pranzo e cena per ognuno dei 7 giorni) per questo profilo:\n\n${buildContestoProfilo(
          profilo,
        )}`,
      },
    ],
    output_config: {
      effort: "low",
      format: zodOutputFormat(MealPlanSchema),
    },
  }).finalMessage();

  if (!response.parsed_output) {
    throw new Error("Claude non ha restituito un piano valido.");
  }

  return response.parsed_output;
}

// Un pasto cambiato, con il giorno a cui appartiene — il "tipo" dentro
// `pasto` dice già a QUALE pasto di quel giorno si riferisce, non serve un
// campo separato. Vedi il commento su ModificaOutputSchema per il perché.
const PastoModificatoSchema = z.object({
  giorno: GiornoSchema.shape.giorno,
  pasto: PastoSchema,
});

// SOLO i pasti effettivamente cambiati, non l'intero piano di 21 pasti:
// prima lo schema richiedeva sempre tutti i 7 giorni completi in output,
// anche per una modifica a un solo pasto (es. "mercoledì mangio fuori") —
// misurato dal vivo a 32.9s per modificaPiano da solo, causa principale
// probabile i token di output sprecati a ridescrivere ingredienti/
// nutrizione/preparazione di 20 pasti rimasti identici. Il piano "prima"
// resta comunque nel messaggio inviato all'AI (così può ancora ragionare
// su varietà/ingredienti esistenti), cambia solo cosa deve RESTITUIRE.
const ModificaOutputSchema = z.object({
  modifica_applicata: z.boolean(),
  motivo_rifiuto: z.string().nullable(),
  pasti_modificati: z.array(PastoModificatoSchema),
});

export type RisultatoModifica = {
  modificaApplicata: boolean;
  motivoRifiuto: string | null;
  giorni: Giorno[];
  usage: UsageChiamataAI;
  costoStimatoUsd: number;
};

// Una richiesta di modifica precedente in questa stessa conversazione (sullo
// stesso piano), con l'esito — serve a capire riferimenti impliciti come
// "anche lì", "idem per cena", "no, l'altro giorno" nella richiesta attuale.
export type MessaggioCronologia = {
  messaggio: string;
  applicata: boolean;
};

function testoCronologia(cronologia: MessaggioCronologia[]): string {
  if (cronologia.length === 0) return "";

  const righe = cronologia.map(
    (c, i) => `${i + 1}. "${c.messaggio}" → ${c.applicata ? "applicata" : "rifiutata"}`,
  );
  return (
    `Richieste di modifica più recenti in questa conversazione, dalla meno recente (solo per capire a cosa si ` +
    `riferisce la richiesta attuale se usa un riferimento implicito — non riapplicarle, sono già riflesse nel ` +
    `piano attuale sotto):\n${righe.join("\n")}\n\n`
  );
}

// SOLO i pasti che adattaBudget ha davvero cambiato per abbassare il costo,
// non l'intero piano — stesso principio già applicato a ModificaOutputSchema
// sopra (misurato lì: 32.9s → 5.5s, ~6x) e mai estesa qui finora, pur essendo
// la stessa identica chiamata ("riscrivi l'intero piano a 21 pasti" anche
// quando solo una manciata di ingredienti costosi viene sostituita). Riusa
// PastoModificatoSchema definito sopra per ModificaOutputSchema.
const AdattaBudgetOutputSchema = z.object({
  pasti_modificati: z.array(PastoModificatoSchema),
});

export async function modificaPiano(
  profilo: ProfiloPerPiano,
  giorniAttuali: Giorno[],
  messaggioUtente: string,
  dispensa: Map<string, number> = new Map(),
  cronologia: MessaggioCronologia[] = [],
): Promise<RisultatoModifica> {
  const response = await client.messages.stream({
    model: MODEL,
    max_tokens: MAX_TOKENS_PIANO_COMPLETO,
    system:
      "Sei un assistente che modifica un piano settimanale di pasti già esistente, in base a una richiesta " +
      "dell'utente in linguaggio naturale, in italiano. Applica SOLO la modifica richiesta, lasciando invariato " +
      "il resto del piano quando possibile. Le restrizioni alimentari restano un vincolo rigido e non negoziabile: " +
      "se la richiesta dell'utente include un ingrediente o un pasto incompatibile con le restrizioni, NON applicarla. " +
      "In quel caso imposta modifica_applicata a false, spiega brevemente il motivo in motivo_rifiuto (in italiano, " +
      "rivolgendoti direttamente all'utente) e lascia pasti_modificati vuoto (il piano resta quello attuale, invariato). " +
      "Se invece la richiesta è compatibile, applicala, imposta modifica_applicata a true e motivo_rifiuto a null. " +
      "IMPORTANTE: in pasti_modificati restituisci SOLO i pasti che hai davvero cambiato rispetto al piano attuale " +
      "fornito sotto, mai l'intero piano — per ciascun pasto toccato un elemento con il giorno e il pasto aggiornato " +
      "per intero (tutti i campi dello schema, non solo quelli cambiati). Ometti ogni pasto rimasto identico: resta " +
      "comunque nel piano finale, semplicemente non lo rimandi indietro. " +
      "Il piano ha sempre esattamente 21 pasti fissi (7 giorni, colazione pranzo e cena): non puoi aggiungere o togliere " +
      "pasti, ma puoi cambiarne liberamente la composizione. Se la richiesta dice che l'utente mangerà fuori, salterà " +
      "un pasto o non ha bisogno di cucinare per uno specifico pasto (es. 'giovedì mangio fuori', 'salta il pranzo di " +
      "sabato'), NON rifiutarla e non lasciare il pasto invariato: applicala impostando per quel pasto ingredienti: [] " +
      "(array vuoto), nutrizione tutta a 0, preparazione: [] (array vuoto) e nome descrittivo del motivo (es. 'Fuori " +
      "casa — nessuna preparazione necessaria'), diverso per ogni giorno interessato in modo che il nome non si " +
      "ripeta identico più volte nella settimana. Resta comunque un pasto valido nello schema (tutti i campi " +
      "richiesti sono presenti), semplicemente senza ingredienti da comprare né valore nutrizionale. " +
      "Se la richiesta implica un cambiamento significativo " +
      "nella quantità settimanale di un ingrediente o di un nutriente (es. usarne molto di più o di meno), la " +
      "soluzione migliore è quasi sempre cambiare QUALI pasti lo contengono — sostituendo un piatto con un altro " +
      "che usa di più (o di meno) quell'ingrediente — piuttosto che alterare le porzioni di una singola ricetta " +
      "fino a renderle irrealistiche per una persona (es. non proporre mai 800g di pollo in un solo piatto). " +
      "Se la richiesta nomina un ingrediente specifico (es. 'ho già comprato il pollo', 'non voglio più usare le " +
      "uova'), controlla TUTTI i 7 giorni del piano per quell'ingrediente, non solo il pasto più ovvio o il primo " +
      "che lo contiene: se compare in più pasti, applica la stessa modifica a ciascuno di essi in modo coerente — " +
      "altrimenti l'ingrediente resterebbe comunque necessario per gli altri pasti non toccati. " +
      componiIstruzioni([
        ISTRUZIONE_VARIETA,
        ISTRUZIONI_COLAZIONE,
        ISTRUZIONI_INGREDIENTI,
        ISTRUZIONI_NUTRIZIONE,
        ISTRUZIONI_PREPARAZIONE,
        istruzioneDispensa(dispensa),
        istruzioneStagionalita(),
      ]),
    messages: [
      {
        role: "user",
        content:
          `Profilo:\n${buildContestoProfilo(profilo)}\n\n` +
          testoCronologia(cronologia) +
          `Piano attuale (JSON):\n${JSON.stringify({ giorni: giorniAttuali })}\n\n` +
          `Richiesta dell'utente: "${messaggioUtente}"\n\n` +
          "Restituisci SOLO i pasti modificati (vedi istruzioni sopra), non l'intero piano: se la richiesta è " +
          "compatibile con le restrizioni, un elemento in pasti_modificati per ciascun pasto cambiato; se non è " +
          "applicabile, pasti_modificati vuoto.",
      },
    ],
    output_config: {
      // "medium", non "low" come le generazioni massive: qui l'AI deve
      // interpretare con più cura una richiesta mirata (es. "aumenta le
      // proteine di tot grammi"), non solo elencare 21 pasti.
      effort: "medium",
      format: zodOutputFormat(ModificaOutputSchema),
    },
  }).finalMessage();

  if (!response.parsed_output) {
    throw new Error("Claude non ha restituito un piano valido.");
  }

  const costoStimatoUsd = calcolaCostoUsd(response.usage, MODEL);
  // Costo per chiamata, monitorato nei log del server (oltre che salvato
  // per questa conversazione — vedi modifica_messaggi in /api/piano/modifica).
  console.log(
    `modificaPiano: ~$${costoStimatoUsd.toFixed(5)} (${response.usage.input_tokens} input, ${response.usage.output_tokens} output token)`,
  );

  // L'AI restituisce solo i pasti cambiati (vedi ModificaOutputSchema):
  // ricompone qui il piano completo, sostituendo nel piano attuale solo i
  // pasti presenti in pasti_modificati — il resto resta esattamente quello
  // fornito in input, non ripassato dall'AI. Ogni chiamante di
  // modificaPiano continua a ricevere il piano completo (7 giorni), come
  // prima: questo è un dettaglio interno della chiamata AI, non un cambio
  // di contratto verso l'esterno.
  const pastiModificati = response.parsed_output.pasti_modificati;
  const giorni: Giorno[] = giorniAttuali.map((g) => {
    const sostituti = pastiModificati.filter((m) => m.giorno === g.giorno);
    if (sostituti.length === 0) return g;
    return {
      ...g,
      pasti: g.pasti.map((p) => sostituti.find((m) => m.pasto.tipo === p.tipo)?.pasto ?? p),
    };
  });

  return {
    modificaApplicata: response.parsed_output.modifica_applicata,
    motivoRifiuto: response.parsed_output.motivo_rifiuto,
    giorni,
    usage: response.usage,
    costoStimatoUsd,
  };
}

export async function adattaBudget(
  profilo: ProfiloPerPiano,
  giorniAttuali: Giorno[],
  totaleAttualeEur: number,
  budgetEur: number,
  dispensa: Map<string, number> = new Map(),
): Promise<MealPlan> {
  const response = await client.messages.stream({
    model: MODEL,
    max_tokens: MAX_TOKENS_PIANO_COMPLETO,
    system:
      "Sei un assistente che riduce il costo di un piano settimanale di pasti già esistente, in italiano, " +
      "senza violare le restrizioni alimentari (vincolo rigido, non negoziabile) e senza stravolgere le preferenze. " +
      "Riduci il costo totale stimato sostituendo ingredienti costosi con alternative più economiche (es. proteine " +
      "meno pregiate, prodotti di stagione, porzioni più ragionevoli), mantenendo varietà e qualità nutrizionale. " +
      "IMPORTANTE: in pasti_modificati restituisci SOLO i pasti che hai davvero cambiato per abbassare il costo, " +
      "mai l'intero piano — per ciascun pasto toccato un elemento con il giorno e il pasto aggiornato per intero " +
      "(tutti i campi dello schema, non solo quelli cambiati). Ometti ogni pasto rimasto identico: resta comunque " +
      "nel piano finale, semplicemente non lo rimandi indietro. " +
      componiIstruzioni([
        NOTA_COSTO_CONFEZIONI,
        ISTRUZIONE_VARIETA,
        ISTRUZIONE_BATCH_COOKING,
        ISTRUZIONI_COLAZIONE,
        ISTRUZIONI_INGREDIENTI,
        ISTRUZIONI_NUTRIZIONE,
        ISTRUZIONI_PREPARAZIONE,
        istruzioneDispensa(dispensa),
        istruzioneStagionalita(),
      ]),
    messages: [
      {
        role: "user",
        content:
          `Profilo:\n${buildContestoProfilo(profilo)}\n\n` +
          `Piano attuale (JSON):\n${JSON.stringify({ giorni: giorniAttuali })}\n\n` +
          `Il costo REALE di questo piano, calcolato dopo l'acquisto (confezioni intere e fascia del supermercato), è €${totaleAttualeEur.toFixed(2)}, ma il budget settimanale è €${budgetEur}. ` +
          "Il modo più efficace per abbassarlo non è ridurre di poco ogni quantità, ma RIDURRE IL NUMERO DI INGREDIENTI DI BASE DIVERSI E SPECIFICI usati nella settimana " +
          "(riusa le stesse spezie/condimenti/basi in RICETTE DIVERSE invece di introdurre un ingrediente nuovo ogni volta) e sostituire gli ingredienti più costosi — " +
          "le 21 ricette devono però restare 21 piatti distinti, mai lo stesso piatto ripetuto più volte nella settimana. " +
          "Punta a un costo comodamente sotto il budget (non appena sotto), perché l'arrotondamento alle confezioni reali può far risalire il totale. " +
          "Restituisci SOLO i pasti che hai cambiato per rientrare nel budget (vedi istruzioni sopra), non l'intero piano.",
      },
    ],
    output_config: {
      effort: "low",
      format: zodOutputFormat(AdattaBudgetOutputSchema),
    },
  }).finalMessage();

  if (!response.parsed_output) {
    throw new Error("Claude non ha restituito un piano valido.");
  }

  const costoStimatoUsd = calcolaCostoUsd(response.usage, MODEL);
  console.log(
    `adattaBudget: ~$${costoStimatoUsd.toFixed(5)} (${response.usage.input_tokens} input, ${response.usage.output_tokens} output token, ${response.parsed_output.pasti_modificati.length} pasti modificati)`,
  );

  // Stesso merge locale già usato in modificaPiano: l'AI restituisce solo i
  // pasti cambiati, qui si ricompone il piano completo sostituendo nel
  // piano attuale solo quelli presenti in pasti_modificati — il resto resta
  // esattamente quello fornito in input, non ripassato dall'AI. Il
  // contratto esterno di adattaBudget (ritorna sempre {giorni: 7 giorni
  // completi}) resta identico, nessun chiamante da aggiornare.
  const pastiModificati = response.parsed_output.pasti_modificati;
  const giorni: Giorno[] = giorniAttuali.map((g) => {
    const sostituti = pastiModificati.filter((m) => m.giorno === g.giorno);
    if (sostituti.length === 0) return g;
    return {
      ...g,
      pasti: g.pasti.map((p) => sostituti.find((m) => m.pasto.tipo === p.tipo)?.pasto ?? p),
    };
  });

  return { giorni };
}

export async function regeneratePasto(
  profilo: ProfiloPerPiano,
  giorno: string,
  pasto: Pasto,
  ingredientiDaEvitare: string[],
  dispensa: Map<string, number> = new Map(),
  nomiDaEvitare: string[] = [],
): Promise<Pasto> {
  const response = await client.messages.parse({
    model: MODEL,
    max_tokens: 4000,
    system:
      "Sei un assistente che rigenera un singolo pasto di un piano settimanale, in italiano. " +
      "Le restrizioni alimentari sono un vincolo rigido: non includere MAI un ingrediente incompatibile. " +
      componiIstruzioni([
        ISTRUZIONI_COLAZIONE,
        ISTRUZIONI_INGREDIENTI,
        ISTRUZIONI_NUTRIZIONE,
        ISTRUZIONI_PREPARAZIONE,
        istruzioneDispensa(dispensa),
        istruzioneStagionalita(),
      ]),
    messages: [
      {
        role: "user",
        content:
          `Rigenera il ${pasto.tipo} di ${giorno} per questo profilo:\n\n${buildContestoProfilo(profilo, pasto.tipo)}\n\n` +
          (ingredientiDaEvitare.length > 0
            ? `Il pasto precedente proposto (${pasto.nome}) conteneva questi ingredienti a rischio, da evitare assolutamente nella nuova proposta: ${ingredientiDaEvitare.join(", ")}.\n\n`
            : "") +
          (nomiDaEvitare.length > 0
            ? `Questi piatti sono già usati in altri giorni della stessa settimana: ${nomiDaEvitare.join(", ")}. ` +
              "La nuova proposta deve essere una ricetta distinta da tutte queste, non una variante dello stesso piatto " +
              "(va bene riusare gli stessi ingredienti di base, ma la ricetta/il piatto dev'essere diverso)."
            : ""),
      },
    ],
    output_config: {
      effort: "low",
      format: zodOutputFormat(PastoSchema),
    },
  });

  if (!response.parsed_output) {
    throw new Error("Claude non ha restituito un pasto valido.");
  }

  return response.parsed_output;
}

const ProdottoScontrinoSchema = z.object({
  nome: z.string(),
  prezzo_eur: z.number(),
});

const CorrispondenzaScontrinoSchema = z.object({
  nome_lista: z.string(),
  prezzo_stimato_eur: z.number(),
  trovato_sullo_scontrino: z.boolean(),
  nome_scontrino: z.string().nullable(),
  prezzo_scontrino_eur: z.number().nullable(),
});

const ConfrontoScontrinoSchema = z.object({
  // null se lo scontrino non è leggibile o non ha un totale riconoscibile
  // (es. foto sfocata, scontrino tagliato) — mai inventato.
  totale_scontrino_eur: z.number().nullable(),
  leggibile: z.boolean(),
  corrispondenze: z.array(CorrispondenzaScontrinoSchema),
  // prodotti sullo scontrino che non corrispondono a nessun articolo della lista.
  extra_non_in_lista: z.array(ProdottoScontrinoSchema),
});

export type ArticoloListaSpesa = { nome: string; prezzo_stimato_eur: number };
export type RisultatoConfrontoScontrino = z.infer<typeof ConfrontoScontrinoSchema> & {
  usage: UsageChiamataAI;
  costoStimatoUsd: number;
};

/**
 * Legge una foto di uno scontrino (OCR via vision, nessun servizio OCR
 * esterno) ed estrae prodotti e prezzi, confrontandoli con la lista della
 * spesa attesa per la settimana — per ogni articolo della lista, dice se
 * compare sullo scontrino e a quale prezzo, più gli eventuali prodotti
 * extra non previsti. Il confronto semantico (nomi abbreviati/diversi tra
 * scontrino e lista, es. "POLLO PETTO" vs "Petto di pollo") è lasciato
 * all'AI: un matching per stringa esatta fallirebbe quasi sempre su
 * scontrini reali.
 */
export async function confrontaScontrino(
  immagineBase64: string,
  mediaType: "image/jpeg" | "image/png" | "image/webp",
  listaSpesa: ArticoloListaSpesa[],
): Promise<RisultatoConfrontoScontrino> {
  const response = await client.messages.parse({
    model: MODEL,
    max_tokens: 4000,
    system:
      "Sei un assistente che legge la foto di uno scontrino della spesa italiano (OCR) ed estrae i prodotti " +
      "acquistati con i rispettivi prezzi, poi li confronta con la lista della spesa attesa fornita. Se la foto " +
      "non è leggibile (sfocata, tagliata, non è uno scontrino) imposta leggibile a false e totale_scontrino_eur " +
      "a null, senza inventare dati. Per ogni articolo della lista della spesa, cerca una corrispondenza " +
      "sullo scontrino anche se il nome è abbreviato o scritto diversamente (es. \"POLLO PETTO\" sullo scontrino " +
      "corrisponde a \"Petto di pollo\" nella lista): se la trovi, riporta il nome e il prezzo come scritti sullo " +
      "scontrino; se non la trovi, lascia trovato_sullo_scontrino a false. Riporta infine in extra_non_in_lista " +
      "i prodotti sullo scontrino che non corrispondono a nessun articolo della lista. Non arrotondare o " +
      "correggere i prezzi: riportali esattamente come stampati sullo scontrino.",
    messages: [
      {
        role: "user",
        content: [
          { type: "image", source: { type: "base64", media_type: mediaType, data: immagineBase64 } },
          {
            type: "text",
            text: `Lista della spesa attesa per questa settimana (JSON):\n${JSON.stringify(listaSpesa)}`,
          },
        ],
      },
    ],
    output_config: {
      effort: "medium",
      format: zodOutputFormat(ConfrontoScontrinoSchema),
    },
  });

  if (!response.parsed_output) {
    throw new Error("Claude non ha restituito un confronto valido.");
  }

  const costoStimatoUsd = calcolaCostoUsd(response.usage, MODEL);
  console.log(
    `confrontaScontrino: ~$${costoStimatoUsd.toFixed(5)} (${response.usage.input_tokens} input, ${response.usage.output_tokens} output token)`,
  );

  return { ...response.parsed_output, usage: response.usage, costoStimatoUsd };
}
