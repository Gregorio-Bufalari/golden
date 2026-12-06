import { describe, it, expect } from "vitest";
import { ingredientiIncompatibiliConDieta } from "./restrizioni-dieta";

describe("ingredientiIncompatibiliConDieta", () => {
  it("restituisce un array vuoto se non è richiesta nessuna dieta", () => {
    expect(ingredientiIncompatibiliConDieta(["Pollo", "Riso"], [])).toEqual([]);
  });

  it("vegetariano: segnala carne e pesce, non segnala latticini/uova", () => {
    const ingredienti = ["Petto di pollo", "Riso", "Parmigiano", "Uova"];
    expect(ingredientiIncompatibiliConDieta(ingredienti, ["vegetariano"])).toEqual(["Petto di pollo"]);
  });

  it("vegano: segnala anche latticini, uova e miele, oltre a carne/pesce", () => {
    const ingredienti = ["Salmone", "Parmigiano", "Uova", "Miele", "Riso"];
    expect(ingredientiIncompatibiliConDieta(ingredienti, ["vegano"])).toEqual([
      "Salmone",
      "Parmigiano",
      "Uova",
      "Miele",
    ]);
  });

  it("lattosio: segnala solo i latticini, non carne/pesce/uova", () => {
    const ingredienti = ["Pollo", "Mozzarella", "Uova", "Burro"];
    expect(ingredientiIncompatibiliConDieta(ingredienti, ["lattosio"])).toEqual(["Mozzarella", "Burro"]);
  });

  it("un piatto senza ingredienti animali non viene segnalato per nessuna dieta", () => {
    const ingredienti = ["Riso", "Lenticchie", "Pomodoro", "Olio EVO"];
    expect(ingredientiIncompatibiliConDieta(ingredienti, ["lattosio", "vegetariano", "vegano"])).toEqual([]);
  });
});
