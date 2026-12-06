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

  it("con un budget dichiarato, il totale calibrato (groceryList, non il costo grezzo per ricetta) converge verso il target", () => {
    // Target scelto per questo catalogo sintetico (ingredienti quasi tutti
    // senza alcuna possibilità di condivisione tra ricette — vedi test
    // sotto per quel caso): il totale calibrato minimo raggiungibile satura
    // attorno a 253€ per target più bassi, poi segue il target. 300 è il
    // primo valore per cui il vincolo è davvero quello attivo.
    const target = 300;
    const risultato = selezionaScenario(catalogoSintetico(), profiloBase, {
      supermercato: null,
      targetBudget: target,
    });
    expect(risultato.groceryList.totale_stimato).toBeGreaterThan(target * 0.75);
    expect(risultato.groceryList.totale_stimato).toBeLessThan(target * 1.25);
  });

  // Il punto dell'algoritmo di selezione (vedi costoMarginaleRicetta/carrello
  // in selezione-piano.ts, aggiunto dopo il finding sul catalogo pilota in
  // HANDOFF.md): a parità di costo RICETTA PER RICETTA (costoBase), punta
  // al costo REALE con arrotondamento a confezione — che può essere molto
  // più basso per un ingrediente già comprato per un'altra ricetta della
  // stessa settimana che per uno mai visto prima. Qui due famiglie di
  // ricette hanno lo STESSO costoBase (0.5€) ma un ingrediente diverso:
  // una lo condivide sempre con le altre ricette "condiviso" (poche
  // confezioni aperte in tutta la settimana), l'altra lo introduce ogni
  // volta ex novo (una confezione intera a testa, mai più riusata) — e
  // pesa 5x di più per grammo. Con un budget stretto, l'algoritmo sceglie
  // quasi sempre la prima: non lo avrebbe potuto fare puntando al costoBase
  // grezzo, identico per le due famiglie.
  it("con budget stretto preferisce ricette che condividono un ingrediente già nel carrello, anche se il costoBase è identico", () => {
    const catalogo: RicettaCatalogo[] = [];
    for (const tipo of TIPI) {
      for (let i = 0; i < 8; i++) {
        catalogo.push(
          ricetta({
            tipo,
            nome: `${tipo} condiviso ${i}`,
            ingredienti: [
              ingrediente({ nome: "Spezia base", quantita: 50, unita: "g", reparto: "Dispensa", prezzo_stimato_eur: 0.5 }),
            ],
          }),
        );
        catalogo.push(
          ricetta({
            tipo,
            nome: `${tipo} isolato ${i}`,
            ingredienti: [
              ingrediente({ nome: `Spezia isolata ${tipo} ${i}`, quantita: 10, unita: "g", reparto: "Dispensa", prezzo_stimato_eur: 0.5 }),
            ],
          }),
        );
      }
    }

    const risultato = selezionaScenario(catalogo, profiloBase, { supermercato: null, targetBudget: 1 });
    const nomi = risultato.giorni.flatMap((g) => g.pasti.map((p) => p.nome));
    expect(nomi.every((n) => n.includes("condiviso"))).toBe(true);
    // 3 confezioni da 500g (21 x 50g = 1050g) a 0.01€/g invece di 21
    // confezioni separate da 500g a 0.05€/g.
    expect(risultato.groceryList.totale_stimato).toBeCloseTo(15, 0);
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
