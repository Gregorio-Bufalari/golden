import { describe, it, expect } from "vitest";
import { restrizioniIncompatibili, costoBase, compatibileConRestrizioni, type RicettaCatalogo } from "./catalogo-ricette";
import { ingrediente, pasto } from "@/test/fixtures/piano-esempio";

function ricetta(overrides: Partial<RicettaCatalogo> & Pick<RicettaCatalogo, "tipo" | "nome" | "ingredienti">): RicettaCatalogo {
  return {
    id: overrides.nome,
    cucina: null,
    ...pasto(overrides),
    ...overrides,
  };
}

describe("restrizioniIncompatibili", () => {
  it("una ricetta senza ingredienti a rischio non risulta incompatibile con nessuna restrizione", () => {
    expect(restrizioniIncompatibili([ingrediente({ nome: "Riso" }), ingrediente({ nome: "Pomodoro" })])).toEqual([]);
  });

  it("segnala Glutine (celiachia) per un ingrediente non adatto", () => {
    expect(restrizioniIncompatibili([ingrediente({ nome: "Pasta di semola" })])).toContain("Glutine (celiachia)");
  });

  it("segnala Glutine (celiachia) anche per un ingrediente solo 'da verificare' (nessuna via di mezzo nel catalogo)", () => {
    expect(restrizioniIncompatibili([ingrediente({ nome: "Dado vegetale" })])).toContain("Glutine (celiachia)");
  });

  it("segnala Frutta a guscio, Uova, Pesce/Crostacei quando presenti", () => {
    const risultato = restrizioniIncompatibili([
      ingrediente({ nome: "Mandorle" }),
      ingrediente({ nome: "Uova" }),
      ingrediente({ nome: "Salmone" }),
    ]);
    expect(risultato).toEqual(
      expect.arrayContaining(["Frutta a guscio", "Uova", "Pesce/Crostacei"]),
    );
  });

  it("segnala Lattosio, Vegetariano e Vegano per un piatto con carne e formaggio", () => {
    const risultato = restrizioniIncompatibili([ingrediente({ nome: "Pollo" }), ingrediente({ nome: "Parmigiano" })]);
    expect(risultato).toEqual(expect.arrayContaining(["Lattosio", "Vegetariano", "Vegano"]));
  });

  it("un piatto di solo riso e verdure non è incompatibile con Vegetariano/Vegano/Lattosio", () => {
    const risultato = restrizioniIncompatibili([ingrediente({ nome: "Riso" }), ingrediente({ nome: "Zucchine" })]);
    expect(risultato).not.toEqual(expect.arrayContaining(["Lattosio", "Vegetariano", "Vegano"]));
  });
});

describe("costoBase", () => {
  it("somma il prezzo stimato di tutti gli ingredienti", () => {
    const r = ricetta({
      tipo: "pranzo",
      nome: "Riso e lenticchie",
      ingredienti: [
        ingrediente({ nome: "Riso", prezzo_stimato_eur: 1.2 }),
        ingrediente({ nome: "Lenticchie", prezzo_stimato_eur: 2.3 }),
      ],
    });
    expect(costoBase(r)).toBeCloseTo(3.5);
  });
});

describe("compatibileConRestrizioni", () => {
  const pastaAlPomodoro = ricetta({
    tipo: "pranzo",
    nome: "Pasta al pomodoro",
    ingredienti: [ingrediente({ nome: "Pasta di semola" }), ingrediente({ nome: "Pomodoro" })],
  });

  it("restituisce true quando il profilo non ha restrizioni", () => {
    expect(compatibileConRestrizioni(pastaAlPomodoro, [])).toBe(true);
  });

  it("restituisce false per un profilo con Glutine (celiachia) se la ricetta contiene glutine", () => {
    expect(compatibileConRestrizioni(pastaAlPomodoro, ["Glutine (celiachia)"])).toBe(false);
  });

  it("restituisce true per un profilo con una restrizione diversa da quelle della ricetta", () => {
    expect(compatibileConRestrizioni(pastaAlPomodoro, ["Pesce/Crostacei"])).toBe(true);
  });
});
