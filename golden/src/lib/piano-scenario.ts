import "server-only";
import { generateMealPlan, type ProfiloPerPiano } from "./claude";
import { validaGiorni, adattaEntroBudget, type GiornoValidato } from "./piano-validazione";
import type { GroceryList, ConsumoDispensa } from "./grocery";

// Estratto da /api/piano/generate/route.ts: logica condivisa con
// /api/piano/generate/scenario/route.ts, che genera UN SOLO scenario per
// richiesta (invece di tutti e 3 in un'unica risposta) quando il profilo ha
// un budget settimanale — vedi commento su DELTA_RISPARMIO più sotto per il
// perché.

// Percentuali relative al budget settimanale dichiarato (non al costo reale
// di Equilibrato): così i 3 target sono noti in anticipo, senza dover
// aspettare che Equilibrato finisca per calcolare gli altri due — permette
// di generare tutti e 3 gli scenari in vero parallelo, ciascuno con la sua
// chiamata HTTP indipendente, mostrando ogni scenario in UI non appena è
// pronto invece di aspettarli tutti insieme (vedi BACKLOG.md, "Bug E").
export const DELTA_RISPARMIO = 0.8;
export const DELTA_ABBONDANTE = 1.2;

export type ChiaveScenario = "risparmio" | "equilibrato" | "abbondante";

export const ETICHETTA_SCENARIO: Record<ChiaveScenario, string> = {
  risparmio: "Risparmio",
  equilibrato: "Equilibrato",
  abbondante: "Più abbondante",
};

export function targetBudgetScenario(budgetSettimanale: number, chiave: ChiaveScenario): number {
  if (chiave === "risparmio") return Math.round(budgetSettimanale * DELTA_RISPARMIO);
  if (chiave === "abbondante") return Math.round(budgetSettimanale * DELTA_ABBONDANTE);
  return budgetSettimanale;
}

export type RisultatoScenario = {
  giorni: GiornoValidato[];
  groceryList: GroceryList;
  consumiDispensa: ConsumoDispensa[];
  budgetSuperato: boolean;
};

/**
 * Genera un piano completo per un target di budget, lo valida (sicurezza +
 * varietà) e lo adatta al budget se serve.
 */
export async function generaScenario(
  profiloInput: ProfiloPerPiano,
  dispensa: Map<string, number>,
  fattore: number,
  supermercato: string | null,
  targetBudget: number | null,
): Promise<RisultatoScenario> {
  const profiloScenario: ProfiloPerPiano = { ...profiloInput, budget_settimanale: targetBudget };
  const plan = await generateMealPlan(profiloScenario, dispensa);
  const giorniBase = await validaGiorni(profiloScenario, plan.giorni, dispensa);
  // adattaEntroBudget applica anche il controllo varietà internamente (sui
  // giorni iniziali e dopo ogni eventuale adattamento budget), non serve
  // richiamare assicuraVarieta qui.
  const adattato = await adattaEntroBudget(profiloScenario, giorniBase, supermercato, targetBudget, dispensa, fattore);

  return {
    giorni: adattato.giorni,
    groceryList: adattato.groceryList,
    consumiDispensa: adattato.consumiDispensa,
    budgetSuperato: Boolean(targetBudget && adattato.groceryList.totale_stimato > targetBudget),
  };
}
