import { NextResponse } from "next/server";
import { createAdminClient } from "@/lib/supabase/admin";
import { modificaPiano, type ProfiloPerPiano, type Giorno, type MessaggioCronologia } from "@/lib/claude";
import { validaGiorni, adattaEntroBudget } from "@/lib/piano-validazione";
import { leggiDispensa, dispensaSenzaVersione, sostituisciConsumiDispensa } from "@/lib/dispensa";
import { calcolaFattoreCalibrazionePerProfilo } from "@/lib/calibrazione-prezzi";
import { prodottiCorrispondenti, type GroceryList, type ConsumoDispensa } from "@/lib/grocery";

// Vedi la stessa impostazione in /api/piano/generate: più chiamate a Claude
// in sequenza possono superare il limite di default di Vercel.
export const maxDuration = 300;

// Quante richieste di modifica passate (su QUESTO piano) includere come
// contesto conversazionale nella chiamata — abbastanza per capire un
// riferimento implicito ("anche lì", "idem per cena"), non l'intera
// cronologia: più messaggi = più token input ad ogni chiamata successiva.
const CRONOLOGIA_MAX = 5;

export async function POST(request: Request) {
  const { token, messaggio } = await request.json();

  if (!token || typeof token !== "string") {
    return NextResponse.json({ error: "Token mancante." }, { status: 400 });
  }
  if (!messaggio || typeof messaggio !== "string" || !messaggio.trim()) {
    return NextResponse.json({ error: "Messaggio mancante." }, { status: 400 });
  }

  const supabase = createAdminClient();

  const { data: profile, error: profileError } = await supabase
    .from("profiles")
    .select(
      "id, restrizioni, obiettivo, preferenze, tempo_max_cucina, household_size, supermercato, budget_settimanale, obiettivi_nutrizionali",
    )
    .eq("link_token", token)
    .single();

  if (profileError || !profile) {
    return NextResponse.json({ error: "Profilo non trovato." }, { status: 404 });
  }

  const { data: pianoAttuale } = await supabase
    .from("weekly_plans")
    .select("id, settimana, meal_plan, grocery_list, consumi_dispensa")
    .eq("profile_id", profile.id)
    .order("settimana", { ascending: false })
    .order("created_at", { ascending: false })
    .limit(1)
    .maybeSingle();

  if (!pianoAttuale?.meal_plan?.giorni) {
    return NextResponse.json(
      { error: "Nessun piano da modificare: generane uno prima." },
      { status: 400 },
    );
  }
  const pianoAttualeId: string = pianoAttuale.id;

  const profiloInput: ProfiloPerPiano = {
    restrizioni: profile.restrizioni || [],
    obiettivo: profile.obiettivo,
    preferenze: profile.preferenze,
    tempo_max_cucina: profile.tempo_max_cucina,
    household_size: profile.household_size,
    budget_settimanale: profile.budget_settimanale,
    obiettivi_nutrizionali: profile.obiettivi_nutrizionali,
  };

  const profileId: string = profile.id;
  const vecchioRimasto = (pianoAttuale.grocery_list as GroceryList | null)?.rimasto ?? [];
  const vecchiConsumi = (pianoAttuale.consumi_dispensa as ConsumoDispensa[] | null) ?? [];

  // Memoria conversazionale: le ultime richieste di modifica su QUESTO
  // piano, più vecchia prima — così l'AI può capire un riferimento
  // implicito nella richiesta attuale (vedi testoCronologia in claude.ts).
  const { data: messaggiPrecedenti } = await supabase
    .from("modifica_messaggi")
    .select("messaggio, modifica_applicata")
    .eq("weekly_plan_id", pianoAttualeId)
    .order("created_at", { ascending: false })
    .limit(CRONOLOGIA_MAX);

  const cronologia: MessaggioCronologia[] = (messaggiPrecedenti || [])
    .reverse()
    .map((m) => ({ messaggio: m.messaggio, applicata: m.modifica_applicata }));

  // Registra questo scambio nella cronologia della conversazione (sia che
  // la modifica sia stata applicata o rifiutata — un rifiuto fa comunque
  // parte del contesto per la richiesta successiva) e il costo stimato
  // della chiamata, per monitorarlo nel tempo.
  async function registraMessaggio(
    applicata: boolean,
    motivoRifiuto: string | null,
    usage?: { input_tokens: number; output_tokens: number },
    costoStimatoUsd?: number,
  ): Promise<void> {
    const { error } = await supabase.from("modifica_messaggi").insert({
      weekly_plan_id: pianoAttualeId,
      messaggio: messaggio.trim(),
      modifica_applicata: applicata,
      motivo_rifiuto: motivoRifiuto,
      input_tokens: usage?.input_tokens ?? null,
      output_tokens: usage?.output_tokens ?? null,
      costo_stimato_usd: costoStimatoUsd ?? null,
    });
    if (error) console.error("modifica_messaggi insert error:", error);
  }

  let giorniValidati;
  let groceryList;
  let budgetSuperato = false;
  let nuoviConsumi: ConsumoDispensa[] = [];
  let ingredientiGiaPosseduti: string[] = [];

  // La dispensa attuale include già l'effetto della versione precedente di
  // QUESTO piano (consumi/avanzi applicati quando fu generato). Per
  // ricalcolare la nuova lista della spesa — e per segnalare all'AI cosa è
  // già disponibile — serve la dispensa "vera" di prima, altrimenti gli
  // avanzi non ancora reali di questa versione verrebbero trattati come
  // scorte già disponibili. Letta PRIMA di modificaPiano, così anche la
  // modifica stessa (es. "Proponi un piatto diverso", "Sostituisci X") può
  // tenerne conto.
  const dispensaAttuale = await leggiDispensa(supabase, profileId);
  const dispensaBase = dispensaSenzaVersione(dispensaAttuale, vecchiConsumi, vecchioRimasto);

  try {
    const risultato = await modificaPiano(
      profiloInput,
      pianoAttuale.meal_plan.giorni as Giorno[],
      messaggio.trim(),
      dispensaBase,
      cronologia,
    );

    await registraMessaggio(
      risultato.modificaApplicata,
      risultato.motivoRifiuto,
      risultato.usage,
      risultato.costoStimatoUsd,
    );

    if (!risultato.modificaApplicata) {
      return NextResponse.json({
        modifica_applicata: false,
        motivo_rifiuto:
          risultato.motivoRifiuto ||
          "Non posso applicare questa modifica perché è incompatibile con le tue restrizioni alimentari.",
        settimana: pianoAttuale.settimana,
        giorni: pianoAttuale.meal_plan.giorni,
      });
    }

    const fattore = await calcolaFattoreCalibrazionePerProfilo(supabase, profileId, profile.supermercato);

    const giorniBase = await validaGiorni(profiloInput, risultato.giorni, dispensaBase);
    const adattato = await adattaEntroBudget(
      profiloInput,
      giorniBase,
      profile.supermercato,
      profile.budget_settimanale,
      dispensaBase,
      fattore,
    );
    giorniValidati = adattato.giorni;
    groceryList = adattato.groceryList;
    budgetSuperato = adattato.budgetSuperato;
    nuoviConsumi = adattato.consumiDispensa;
    ingredientiGiaPosseduti = risultato.ingredientiGiaPosseduti;
  } catch (err) {
    console.error("modificaPiano error:", err);
    return NextResponse.json(
      { error: "Non sono riuscito ad applicare la modifica. Riprova." },
      { status: 502 },
    );
  }

  await sostituisciConsumiDispensa(
    supabase,
    profileId,
    dispensaAttuale,
    vecchiConsumi,
    vecchioRimasto,
    nuoviConsumi,
    groceryList.rimasto,
    pianoAttuale.settimana,
  );

  const { error: updateError } = await supabase
    .from("weekly_plans")
    .update({
      meal_plan: { giorni: giorniValidati },
      grocery_list: groceryList,
      consumi_dispensa: nuoviConsumi,
      budget_stimato: groceryList.totale_stimato,
    })
    .eq("id", pianoAttuale.id);

  if (updateError) {
    console.error("weekly_plans update error:", updateError);
    return NextResponse.json(
      { error: "Modifica applicata ma non sono riuscito a salvarla." },
      { status: 500 },
    );
  }

  // "Ho già comprato X" (vedi ingredienti_gia_posseduti in claude.ts): non
  // è un cambio di ricetta, spunta direttamente il prodotto nella lista
  // della spesa — stesso meccanismo/tabella della spunta manuale in
  // spesa/actions.ts, solo innescato dalla chat invece che da un tap.
  // Il nome non arriva mai identico a quello in lista (l'utente dice
  // "pollo", la lista ha "Petto di pollo"): prodottiCorrispondenti fa il
  // confronto per sottostringa. Tollerante a spesa_stato non ancora
  // creata sul database, stesso pattern già usato in spesa/page.tsx.
  const prodottiSegnati: string[] = [];
  for (const nomeDetto of ingredientiGiaPosseduti) {
    const corrispondenti = prodottiCorrispondenti(nomeDetto, groceryList);
    for (const prodotto of corrispondenti) {
      try {
        const { error } = await supabase
          .from("spesa_stato")
          .upsert({ weekly_plan_id: pianoAttuale.id, prodotto, acquistato: true }, { onConflict: "weekly_plan_id,prodotto" });
        if (error) throw error;
        prodottiSegnati.push(prodotto);
      } catch (err) {
        console.error("spesa_stato upsert error:", err);
      }
    }
  }

  return NextResponse.json({
    modifica_applicata: true,
    settimana: pianoAttuale.settimana,
    giorni: giorniValidati,
    grocery_list: groceryList,
    budget_superato: budgetSuperato,
    budget_settimanale: profile.budget_settimanale,
    prodotti_gia_posseduti_segnati: prodottiSegnati,
  });
}
