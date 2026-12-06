import "server-only";
// Script standalone (non parte dell'app Next.js, mai importato da nessuna
// route) per generare il catalogo pilota di ricette — vedi conversazione
// col founder, 6 dicembre 2026 (eliminare le chiamate AI dalla
// generazione settimanale sostituendo generaScenario con una selezione
// deterministica da catalogo, vedi selezione-piano.ts). Genera con Claude
// UNA TANTUM, offline: le chiamate AI restano solo qui, mai a runtime.
//
// Esecuzione (dalla cartella golden/golden, con ANTHROPIC_API_KEY
// presente nell'ambiente): la condizione --conditions=react-server è
// necessaria perché "server-only" (importato da claude.ts/
// catalogo-ricette.ts) lancia un errore fuori da un bundler Next.js/React
// Server Components — fuori da lì risolve di default al branch che
// lancia l'errore, non a quello no-op (vedi node_modules/server-only/
// package.json: condizione "react-server" vs "default").
//
//   NODE_OPTIONS="--conditions=react-server" npx tsx scripts/genera-catalogo-pilota.ts

import fs from "node:fs";
import path from "node:path";
import Anthropic from "@anthropic-ai/sdk";
import { z } from "zod";
import { zodOutputFormat } from "@anthropic-ai/sdk/helpers/zod";
import { REPARTI } from "../src/lib/claude";
import { restrizioniIncompatibili, type RicettaCatalogo } from "../src/lib/catalogo-ricette";
import { calcolaCostoUsd } from "../src/lib/costo-ai";

const MODEL = process.env.ANTHROPIC_MODEL || "claude-sonnet-5-5";
const client = new Anthropic();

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

const RicettaGenerataSchema = z.object({
  nome: z.string(),
  ingredienti: z.array(IngredienteSchema),
  tempo_preparazione_min: z.number(),
  nutrizione: NutrizioneSchema,
  preparazione: z.array(z.string()),
  cucina: z.string().nullable(),
});

const BatchSchema = z.object({ ricette: z.array(RicettaGenerataSchema) });

type Tipo = "colazione" | "pranzo" | "cena";
type RicettaGenerata = z.infer<typeof RicettaGenerataSchema>;

const RICETTE_PER_TIPO = 15; // 3 tipi x 15 = 45 ricette totali, dentro il range 30-50 concordato
const RICETTE_PER_CHIAMATA = 8; // batch piccoli: meno rischio di troncamento, più facilità di rigenerare un batch fallito

let costoTotaleUsd = 0;

async function generaBatch(tipo: Tipo, quantita: number, giaGenerati: string[]): Promise<RicettaGenerata[]> {
  const response = await client.messages.stream({
    model: MODEL,
    max_tokens: 16000,
    system:
      "Genera ricette italiane per un catalogo di piatti per un'app di meal planning, in italiano. " +
      "Varia deliberatamente la composizione: NON renderle tutte 'sicure' per ogni restrizione " +
      "alimentare — un catalogo utile contiene sia piatti con glutine/frutta a guscio/uova/pesce/carne/" +
      "latticini sia piatti che ne sono privi, in proporzioni realistiche (circa metà delle ricette senza " +
      "glutine, un terzo vegetariane, una minoranza vegane, qualcuna con frutta a guscio o pesce). " +
      "Varia anche lo stile di cucina (es. Italiana, Mediterranea, Asiatica, Altro) e la fascia di prezzo " +
      "(alcune ricette economiche, altre più costose). Ogni ricetta ha ingredienti con prezzo stimato " +
      "realistico in euro (prezzo di mercato italiano al dettaglio), valori nutrizionali per porzione " +
      "(buon senso nutrizionale, non serve un database ufficiale), 3-6 passaggi di preparazione chiari " +
      "per chi ha poca esperienza in cucina, tempo di preparazione realistico in minuti. " +
      `Reparti validi per ogni ingrediente: ${REPARTI.join(", ")}.` +
      (giaGenerati.length > 0 ? ` Non ripetere questi nomi già usati nel catalogo: ${giaGenerati.join(", ")}.` : ""),
    messages: [
      {
        role: "user",
        content:
          `Genera esattamente ${quantita} ricette distinte di tipo "${tipo}", ciascuna con un campo "cucina" ` +
          `che indica lo stile (es. "Italiana", "Asiatica", "Mediterranea", "Altro").`,
      },
    ],
    output_config: { effort: "low", format: zodOutputFormat(BatchSchema) },
  }).finalMessage();

  if (!response.parsed_output) {
    throw new Error(`Claude non ha restituito un batch valido per ${tipo}.`);
  }
  const costo = calcolaCostoUsd(response.usage, MODEL);
  costoTotaleUsd += costo;
  console.log(
    `  batch ${tipo} (${quantita} ricette): ${response.usage.input_tokens} input, ${response.usage.output_tokens} output token, ~$${costo.toFixed(5)}`,
  );
  return response.parsed_output.ricette;
}

async function generaTipo(tipo: Tipo): Promise<RicettaGenerata[]> {
  const risultato: RicettaGenerata[] = [];
  while (risultato.length < RICETTE_PER_TIPO) {
    const quantita = Math.min(RICETTE_PER_CHIAMATA, RICETTE_PER_TIPO - risultato.length);
    const nomiGiaGenerati = risultato.map((r) => r.nome);
    const batch = await generaBatch(tipo, quantita, nomiGiaGenerati);
    risultato.push(...batch);
  }
  return risultato;
}

const RESTRIZIONI_DA_VERIFICARE = [
  "Glutine (celiachia)",
  "Lattosio",
  "Vegetariano",
  "Vegano",
  "Frutta a guscio",
  "Uova",
  "Pesce/Crostacei",
];

function stampaCopertura(catalogo: RicettaCatalogo[], tipo: Tipo): void {
  const perTipo = catalogo.filter((r) => r.tipo === tipo);
  console.log(`\n${tipo}: ${perTipo.length} ricette totali`);
  for (const restrizione of RESTRIZIONI_DA_VERIFICARE) {
    const compatibili = perTipo.filter((r) => !restrizioniIncompatibili(r.ingredienti).includes(restrizione));
    console.log(`  compatibili con "${restrizione}": ${compatibili.length}/${perTipo.length}`);
  }
}

async function main() {
  const tipi: Tipo[] = ["colazione", "pranzo", "cena"];
  const catalogo: RicettaCatalogo[] = [];
  let idSeq = 1;

  for (const tipo of tipi) {
    console.log(`Genero ${RICETTE_PER_TIPO} ricette di tipo ${tipo}...`);
    const generate = await generaTipo(tipo);
    for (const r of generate) {
      catalogo.push({ id: `pilota-${idSeq++}`, tipo, ...r });
    }
  }

  for (const tipo of tipi) stampaCopertura(catalogo, tipo);

  const outPath = path.resolve(process.cwd(), "src/data/ricette-catalogo-pilota.json");
  fs.mkdirSync(path.dirname(outPath), { recursive: true });
  fs.writeFileSync(outPath, JSON.stringify(catalogo, null, 2));
  console.log(`\nScritto ${catalogo.length} ricette in ${outPath}`);
  console.log(`Costo stimato totale: ~$${costoTotaleUsd.toFixed(4)} (vedi i log per chiamata sopra)`);
}

main().catch((err) => {
  console.error(err);
  process.exit(1);
});
