import { describe, it, expect } from "vitest";
import { selezionaScenario } from "./selezione-piano";
import type { RicettaCatalogo } from "./catalogo-ricette";
import { ingrediente, pasto } from "@/test/fixtures/piano-esempio";
import type { ProfiloPerPiano, Pasto } from "./claude";

function ricetta(overrides: Partial<RicettaCatalogo> & Pick<RicettaCatalogo, "tipo" | "nome" | "ingredienti">): RicettaCatalogo {
  return {
    id: overrides.nome,
    cucina: null,
    ...pasto(overrides),
    ...overrides,
  };
}

const TIPI: Pasto["tipo"][] = ["colazione", "pranzo", "cena"];

/**
 * Per ogni tipo di pasto: 8 ricette "sicure" (prezzo 2-9€, nessun
 * allergene/carne/latticini), 2 col glutine (prezzo 2-3€, da escludere
 * per un profilo celiaco), 1 con pollo (prezzo 4€, da escludere per
 * vegetariano/vegano).
 */
function catalogoSintetico(): RicettaCatalogo[] {
  const ricette: RicettaCatalogo[] = [];
  for (const tipo of TIPI) {
    for (let i = 0; i < 8; i++) {
      ricette.push(
        ricetta({
          tipo,
          nome: `${tipo} sicura ${i}`,
          ingredienti: [ingrediente({ nome: `Ingrediente base ${tipo} ${i}`, prezzo_stimato_eur: 2 + i })],
          cucina: i % 2 === 0 ? "Italiana" : "Altro",
        }),
      );
    }
    ricette.push(
      ricetta({
        tipo,
        nome: `${tipo} con glutine A`,
        ingredienti: [ingrediente({ nome: "Pasta di semola", prezzo_stimato_eur: 3 })],
      }),
    );
    ricette.push(
      ricetta({
        tipo,
        nome: `${tipo} con glutine B`,
        ingredienti: [ingrediente({ nome: "Pane", prezzo_stimato_eur: 2 })],
      }),
    );
    ricette.push(
      ricetta({
        tipo,
        nome: `${tipo} con pollo`,
        ingredienti: [ingrediente({ nome: "Pollo", prezzo_stimato_eur: 4 })],
      }),
    );
  }
  return ricette;
}

function costoBaseIngredienti(nomi: string[], catalogo: RicettaCatalogo[]): number {
  return nomi
    .map((nome) => catalogo.find((r) => r.nome === nome))
    .reduce((tot, r) => tot + (r ? r.ingredienti.reduce((t, i) => t + i.prezzo_stimato_eur, 0) : 0), 0);
}

const profiloBase: ProfiloPerPiano = {
  restrizioni: [],
  obiettivo: null,
  preferenze: null,
  tempo_max_cucina: null,
  household_size: 2,
  budget_settimanale: null,
};

describe("selezionaScenario", () => {
  it("esclude ogni ricetta col glutine per un profilo celiaco", () => {
    const profilo: ProfiloPerPiano = { ...profiloBase, restrizioni: ["Glutine (celiachia)"] };
    const risultato = selezionaScenario(catalogoSintetico(), profilo, { supermercato: null });

    const nomi = risultato.giorni.flatMap((g) => g.pasti.map((p) => p.nome));
    expect(nomi.some((n) => n.includes("con glutine"))).toBe(false);
  });

  it("esclude ogni ricetta con pollo per un profilo vegano", () => {
    const profilo: ProfiloPerPiano = { ...profiloBase, restrizioni: ["Vegano"] };
    const risultato = selezionaScenario(catalogoSintetico(), profilo, { supermercato: null });

    const nomi = risultato.giorni.flatMap((g) => g.pasti.map((p) => p.nome));
    expect(nomi.some((n) => n.includes("con pollo"))).toBe(false);
  });

  it("non ripete mai lo stesso nome due volte nella settimana per lo stesso tipo di pasto, quando il pool lo permette", () => {
    const risultato = selezionaScenario(catalogoSintetico(), profiloBase, { supermercato: null });

    for (const tipo of TIPI) {
      const nomiTipo = risultato.giorni.map((g) => g.pasti.find((p) => p.tipo === tipo)!.nome);
      expect(new Set(nomiTipo).size).toBe(7);
    }
  });

  it("restituisce sempre 7 giorni x 3 pasti, nell'ordine atteso dei giorni", () => {
    const risultato = selezionaScenario(catalogoSintetico(), profiloBase, { supermercato: null });
    expect(risultato.giorni.map((g) => g.giorno)).toEqual([
      "Lunedì",
      "Martedì",
      "Mercoledì",
      "Giovedì",
      "Venerdì",
      "Sabato",
      "Domenica",
    ]);
    for (const g of risultato.giorni) {
      expect(g.pasti.map((p) => p.tipo)).toEqual(["colazione", "pranzo", "cena"]);
    }
  });

  it("con un budget dichiarato, il costo base totale delle ricette scelte converge verso il target (tolleranza ±25%)", () => {
    const target = 105; // 5€ a pasto di media su 21 pasti
    const risultato = selezionaScenario(catalogoSintetico(), profiloBase, {
      supermercato: null,
      targetBudget: target,
    });

    const nomi = risultato.giorni.flatMap((g) => g.pasti.map((p) => p.nome));
    const totaleBase = costoBaseIngredienti(nomi, catalogoSintetico());
    expect(totaleBase).toBeGreaterThan(target * 0.75);
    expect(totaleBase).toBeLessThan(target * 1.25);
  });

  it("budgetSuperato è true quando anche le ricette più economiche superano il target", () => {
    const risultato = selezionaScenario(catalogoSintetico(), profiloBase, {
      supermercato: null,
      targetBudget: 1, // irraggiungibile: anche la ricetta più economica costa 2€
    });
    expect(risultato.budgetSuperato).toBe(true);
  });

  it("budgetSuperato è false quando il target è ampiamente raggiungibile", () => {
    const risultato = selezionaScenario(catalogoSintetico(), profiloBase, {
      supermercato: null,
      targetBudget: 1000,
    });
    expect(risultato.budgetSuperato).toBe(false);
  });

  it("esclude i nomi passati in nomiRecentiDaEvitare", () => {
    const risultato = selezionaScenario(catalogoSintetico(), profiloBase, {
      supermercato: null,
      nomiRecentiDaEvitare: ["colazione sicura 0", "colazione sicura 1"],
    });
    const nomiColazione = risultato.giorni.map((g) => g.pasti.find((p) => p.tipo === "colazione")!.nome);
    expect(nomiColazione).not.toContain("colazione sicura 0");
    expect(nomiColazione).not.toContain("colazione sicura 1");
  });

  it("include il favorito passato esattamente in un pasto del tipo giusto", () => {
    const favorito = pasto({
      tipo: "cena",
      nome: "La cena preferita di casa",
      ingredienti: [ingrediente({ nome: "Ingrediente del favorito" })],
    });
    const risultato = selezionaScenario(catalogoSintetico(), profiloBase, {
      supermercato: null,
      favoritoDaIncludere: favorito,
    });

    const nomiCena = risultato.giorni.map((g) => g.pasti.find((p) => p.tipo === "cena")!.nome);
    expect(nomiCena.filter((n) => n === "La cena preferita di casa")).toHaveLength(1);
  });

  it("lancia un errore chiaro se nessuna ricetta del catalogo è compatibile con le restrizioni per un tipo di pasto", () => {
    const soloGlutine: RicettaCatalogo[] = [
      ricetta({ tipo: "colazione", nome: "Pane tostato", ingredienti: [ingrediente({ nome: "Pane" })] }),
      ricetta({ tipo: "pranzo", nome: "Pasta al pomodoro", ingredienti: [ingrediente({ nome: "Pasta di semola" })] }),
      ricetta({ tipo: "cena", nome: "Pasta al pomodoro sera", ingredienti: [ingrediente({ nome: "Pasta di semola" })] }),
    ];
    const profilo: ProfiloPerPiano = { ...profiloBase, restrizioni: ["Glutine (celiachia)"] };

    expect(() => selezionaScenario(soloGlutine, profilo, { supermercato: null })).toThrow();
  });
});
