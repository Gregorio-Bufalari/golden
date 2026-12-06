# Groci — contesto tecnico per riprendere il lavoro

Documento di handoff per una nuova sessione Claude Code, nel caso questa esaurisca lo spazio di
contesto. Riassume stack, architettura, vincoli dell'ambiente e tutto ciò che è stato costruito,
in ordine. Aggiornalo (o riscrivilo) ogni volta che chiudi una sessione di lavoro significativa.

## Cos'è Groci

App di meal-planning settimanale per persone con restrizioni alimentari (nata per un caso
d'uso celiachia + riduzione sprechi). Nessun login: ogni utente ha un `link_token` unico
nell'URL (`/piano/[token]/...`) che identifica il suo profilo. L'AI (Claude) genera il piano
settimanale (pranzo+cena × 7 giorni), la lista della spesa e gestisce le modifiche in linguaggio
naturale; un livello di validazione statica (no AI) applica le garanzie di sicurezza dopo ogni
generazione.

## Stack

- **Next.js 16** (App Router, Turbopack), **React 19**, TypeScript, **Tailwind v4** (`@theme inline`
  in `src/app/globals.css` per i design token)
- **Supabase** Postgres, accesso solo via `createAdminClient()` (service role key, server-only,
  bypassa RLS) — niente login utente, l'unico "auth" è il `link_token`
- **Anthropic Claude** (`@anthropic-ai/sdk`, vedi `src/lib/claude.ts`) per generazione piano,
  modifiche in linguaggio naturale, adattamento budget
- **Vitest** per i test (`npm test`, mai chiamate reali) + uno smoke suite separato
  (`npm run test:smoke`, chiama DAVVERO l'API Anthropic, va eseguito a mano)
- Deploy su **Vercel**, auto-deploy da `master` + preview per ogni PR

Cartella del progetto: `/home/user/golden/golden` (nota: nel repo c'è una sottocartella `golden/`
— i path mostrati da `git diff --stat` cominciano con `golden/...`, ma il lavoro si fa dentro
`/home/user/golden/golden`, la working directory giusta).

## ⚠️ Vincolo d'ambiente critico: Supabase è irraggiungibile da questo sandbox

Il sandbox cloud in cui gira questa sessione **blocca in uscita l'host Supabase reale**
(`<project>.supabase.co` non è nell'allowlist di rete). Qualsiasi chiamata server-side a Supabase
(query, insert, admin client) fallisce con un errore di rete — sia da script ad-hoc sia dentro
`next dev`. Questo vuol dire:

- **Non puoi** avviare l'app normalmente e navigare le pagine reali (`/piano/[token]/...`) per
  verificarle: falliranno tutte al fetch dei dati.
- **Pattern di verifica usato finora**: crea una route temporanea (es. `src/app/previewtmp/page.tsx`)
  che importa il componente/la vista da verificare con **dati finti hardcoded** (nessuna chiamata
  Supabase), avvia `npm run dev`, scatta uno screenshot con Playwright
  (`npx --no-install playwright screenshot -b chromium --viewport-size "390,900" --wait-for-timeout 1000 "http://localhost:3000/previewtmp" "/tmp/out.png"`),
  guardalo col tool Read (legge immagini), **poi cancella sempre** la route temporanea e
  `.next/` prima di committare. Non lasciare mai `previewtmp` nel repo.
- L'**API Anthropic reale invece FUNZIONA** da questo sandbox (c'è `ANTHROPIC_API_KEY` in
  `.env.local`) — per verifiche che contano davvero (es. un cambio ai prompt di generazione),
  usa `npm run test:smoke` con le env var caricate: `set -a && source .env.local && set +a && npm run test:smoke`.
  Questi test costano token veri: usali con criterio, non ad ogni modifica minore.
- Un `next dev` lasciato acceso tra una richiesta e l'altra può sopravvivere come processo
  zombie e far puntare curl/Playwright a codice vecchio. Prima di una verifica nuova, assicurati
  che non ci siano processi `next-server`/`next dev` residui (`ps aux | grep next`), killali con
  `kill -9` se serve, e rigenera `.next/` da zero.

## Workflow Git/PR — IMPORTANTE

L'utente (Gregorio-Bufalari) **merge ogni PR quasi istantaneamente** dopo che la creo (spesso
entro pochi secondi). Questo significa:

1. Branch di lavoro: `claude/nextjs-supabase-setup-bmfb3e` (base `master`).
2. Prima di pushare qualunque commit nuovo, **controlla sempre** se l'ultima PR aperta su questo
   branch è già stata mergiata: `mcp__github__pull_request_read` method `get` sul numero di PR.
   Se è già `merged: true`, quella PR è chiusa per sempre — un nuovo commit sullo stesso branch
   **non vi entra più**.
3. Se la PR precedente è già mergiata, il branch locale/remoto va **riallineato a `master`**
   prima di continuare (vedi sotto), poi si apre una **PR nuova**.
4. Se invece la PR precedente è ancora aperta, i nuovi commit pushati sullo stesso branch
   confluiscono automaticamente in quella PR (nessuna nuova PR da aprire) — utile se l'utente
   dice esplicitamente di voler accumulare più feature in una sola PR prima di mergiare.
5. **Non pushare mai senza aver prima fatto lint + test + build in locale.**

### Come riallineare il branch dopo un merge

Dato che l'utente spesso fa "squash and merge" (o comunque la storia su `master` diverge
dall'identità dei commit del branch anche se il contenuto converge), un semplice `git push`
sul branch dopo un merge viene rifiutato (non fast-forward). La sequenza corretta:

```bash
git fetch origin master
git checkout -B claude/nextjs-supabase-setup-bmfb3e origin/master
# ... fai le modifiche, commit ...
git push -u origin claude/nextjs-supabase-setup-bmfb3e   # o --force-with-lease se serve
```

Questo è esplicitamente autorizzato quando il branch contiene solo storia già mergiata — non è
un'azione distruttiva in quel caso (non si perde nulla: tutto il contenuto è già su `master`).

### Formato PR

Ogni PR include nel corpo un **test plan** con lint/test/build/verifica visiva spuntati, e
termina con il footer di attribuzione Claude (vedi istruzioni di sistema della sessione per il
testo esatto — include un link alla sessione). Titoli brevi e descrittivi in italiano.

## Database — schema e migration

`supabase/schema.sql` è lo **schema canonico completo** (sempre tenuto aggiornato). La cartella
`supabase/migrations/` contiene però i singoli file incrementali, ciascuno con il commento
*"Esegui nel SQL Editor di Supabase sul database esistente"* — **queste migration NON girano in
automatico**, vanno eseguite a mano dall'utente sul progetto Supabase di produzione. Se aggiungi
una tabella: aggiorna `schema.sql` **e** crea un nuovo file in `migrations/` con la stessa
convenzione di nome (`YYYY-MM-DD_descrizione.sql`), e **ricorda esplicitamente all'utente** di
eseguirlo — un bug di questa sessione (crash della pagina Spesa) è nato proprio da una tabella
(`spesa_stato`) mai creata sul DB reale. Query a una tabella mancante di solito restituiscono un
errore invece di far crashare (supabase-js non lancia eccezioni sulle query), ma un **Server
Component** che prova a leggere dati durante il render SSR può comunque rompere l'intera pagina
se non gestito — vedi la sezione "Bug risolti" più sotto per il caso reale.

Tabelle principali (oltre a `profiles`, `weekly_plans`, `checkins` preesistenti):
- `rimanenze` — saldo "dispensa" (avanzi dalla spesa, riusati nei piani futuri)
- `spesa_stato` — spunte "acquistato" per riga della lista spesa
- `feedback_rapido` — feedback binario (pollice su/giù) + commento, uso interno
- `preferiti` — istantanea di un piatto salvato come preferito (nome, ingredienti, nutrizione,
  preparazione), **nessun collegamento al motore di generazione**

## Design system

Definito in `src/app/globals.css`. Palette **sempre chiara** (nessuna dark-mode: fu introdotta
per errore una volta e rimossa esplicitamente su richiesta utente — non reintrodurla mai senza
che sia esplicitamente nel piano approvato):

- `--paper` `#fbfbf6` sfondo di lettura
- `--panel` `#ecf3e0` pannelli/card/header/nav (sage, campionato dal logo)
- `--ink` `#1c1c16` testo (campionato dal logo)
- `--accent` `#425a30` (moss) — azione primaria, stato "selezionato/attivo" ovunque nell'app
- `--accent-fill-text` `#fbfbf6` testo su bottoni pieni accent
- `--clay` `#8c3b32` / `--clay-soft` — rischio/errore (raro, usato apposta)
- `--honey` `#a8742a` / `--honey-soft` — attenzione lieve

Principi: target di tocco minimi 44px ovunque; "profondità tramite colore, non ombra" (pannelli
`bg-panel`, non card con bordo/shadow); punto medio `·` come separatore nei metadati (mai
trattino lungo `—`); niente maiuscolo nelle etichette; niente frecce nei bottoni; nav in basso
(raggiungibile col pollice), mai in alto. Font: Geist Sans per UI, Geist Mono per numeri/prezzi/
quantità.

`src/components/form-kit.tsx` centralizza gli stili dei form (input, label, checkbox, pillole) —
usato sia da Onboarding sia da Impostazioni/Profilo per non farli divergere visivamente.

## Mappa dell'architettura

```
src/lib/claude.ts            — tutte le chiamate AI (generateMealPlan, modificaPiano,
                                adattaBudget, regeneratePasto, confrontaScontrino). Ogni
                                system prompt si compone con componiIstruzioni([...]) da
                                moduli condivisi (ISTRUZIONI_INGREDIENTI, ISTRUZIONE_VARIETA,
                                istruzioneDispensa()...) — la lista esplicita in ogni funzione
                                è la documentazione di cosa quella chiamata sa davvero, vedi
                                il commento sopra componiIstruzioni per la mappa completa.
src/lib/piano-validazione.ts — pipeline di validazione POST-generazione, nessuna chiamata AI
                                fuori da qui per la sicurezza: validaGiorni (controllo glutine
                                a 4 livelli, e in coda fonte_nutrizione per ogni pasto — vedi
                                nutrizione-crea.ts), assicuraVarieta (niente piatti duplicati
                                nella settimana), adattaEntroBudget (retry budget — chiama SEMPRE
                                assicuraVarieta anche internamente, sui giorni iniziali e dopo
                                ogni tentativo, così qualunque chiamante la ottiene gratis)
src/lib/allergeni-check.ts   — classificazione statica per ingrediente a 4 categorie, per 4
                                allergeni (glutine, frutta a guscio, uova, pesce/crostacei —
                                vedi sotto)
src/lib/grocery.ts           — costruzione lista della spesa da un piano validato
src/lib/dispensa.ts          — saldo "rimanenze" tra una settimana e l'altra
src/lib/conservazione.ts     — categoria di conservazione per ingrediente (Frigo)
src/lib/sprechi-evitati.ts   — stima € "sprechi evitati" (Andamento)
src/lib/varieta-giorno.ts    — controllo leggero post-scambio pasti (stesso ingrediente
                                "principale" a pranzo e cena dello stesso giorno?)
src/lib/settimana.ts         — data reale di un giorno della settimana, solo per display
src/lib/quantita.ts          — formattazione quantità per porzione, scalata su household_size
src/lib/scadenza-frigo.ts    — data di scadenza stimata per voce del Frigo (euristica per
                                categoria ingrediente) + giorni mancanti, per il banner.
                                coloreUrgenza(giorni) decide il colore del pallino dai giorni
                                REALI rimanenti (non più dalla sola categoria, vedi conservazione.ts)
src/lib/nutrizione-crea.ts   — tabella statica valori CREA/INRAN (per 100g) + calcolaNutrizionePasto:
                                sostituisce la stima AI col dato ufficiale quando TUTTI gli
                                ingredienti del pasto sono coperti ed espressi in g/kg, mai
                                mischiato nello stesso piatto. Applicato da piano-validazione.ts
                                (applicaFonteNutrizione, in coda a validaGiorni), non un passaggio
                                a parte — vedi "Nutrizione: CREA/INRAN quando copre tutto il
                                piatto..." in Pattern ricorrenti.
src/lib/calibrazione-prezzi.ts — "learning loop" prezzi: fattore correttivo derivato dai
                                check-in passati (spesa_reale vs budget_stimato) PER
                                SUPERMERCATO, applicato sopra la fascia statica in grocery.ts.
                                calcolaFattoreCalibrazionePerProfilo() centralizza la lettura
                                Supabase, riusata da generate/modifica/conferma — non duplicarla.
src/lib/preferiti-scoperta.ts — in modalità Scoperta, sceglie se e quale Preferito includere
                                nel piano di questa settimana (a rotazione, mai lo stesso finché
                                ce n'è un altro in attesa) e lo sostituisce nel piano generato.
                                includiFavoritoNelPiano() va chiamata DOPO adattaEntroBudget
                                (non prima): l'AI che riduce il costo rivede liberamente tutti i
                                pasti e potrebbe alterare il Preferito se fosse già presente.
src/lib/notifiche-scadenza.ts — cosa notificare per le scadenze Frigo (ingredientiInScadenzaDomani),
                                condiviso tra il banner in-app di fallback e la notifica push vera,
                                così i due canali concordano sempre.
src/lib/web-push.ts          — invio di una notifica push via VAPID (richiede VAPID_PUBLIC_KEY/
                                VAPID_PRIVATE_KEY in env); rimuove da sola una sottoscrizione che
                                il servizio push segnala come non più valida (404/410).
src/lib/costo-ai.ts          — calcolaCostoUsd(usage, model): stima in USD di UNA chiamata a
                                Claude dai token in response.usage, tabella prezzi solo per i
                                modelli usati da questa app — aggiorna se cambia ANTHROPIC_MODEL.

src/app/api/piano/generate/route.ts  — genera un piano nuovo (o riusa l'ultimo in modalità
                                        "routine"). Se c'è un piano routine riusabile, salva
                                        subito come prima; altrimenti genera TRE scenari a
                                        budget diverso (vedi "Scenari multipli di budget" più
                                        sotto) e li restituisce SENZA salvarli — li salva solo
                                        /api/piano/conferma, quando l'utente ne sceglie uno.
src/app/api/piano/conferma/route.ts  — salva lo scenario scelto dall'utente: riceve dal client
                                        solo `giorni`, ricalcola SEMPRE lato server lista della
                                        spesa e consumi dispensa (mai fidarsi di quelli mostrati
                                        nel confronto) e ri-passa da validaGiorni — prima volta
                                        in cui un piano arriva "echeggiato" dal client invece che
                                        da Claude, quindi prima volta in cui si rivalida.
src/app/api/piano/modifica/route.ts  — UNICO endpoint per ogni modifica in linguaggio naturale
                                        al piano: "Proponi un piatto diverso", +/- nutrienti,
                                        "Sostituisci"/"Non l'ho trovato", ecc. Passa sempre da
                                        validaGiorni — nessuna validazione duplicata altrove.
                                        Legge/scrive modifica_messaggi: le ultime 5 richieste su
                                        QUESTO piano (memoria conversazionale, vedi
                                        testoCronologia in claude.ts) e il costo stimato di ogni
                                        chiamata (anche loggato in console da modificaPiano).
src/app/api/push/notifica-scadenze/route.ts — invocato una volta al giorno da Vercel Cron (vedi
                                        vercel.json): per ogni profilo con almeno una notifica
                                        push attiva, controlla cosa scade domani e invia la
                                        notifica a tutti i suoi dispositivi sottoscritti.
src/app/api/scontrino/estrai/route.ts — legge la foto di uno scontrino (vision, nessun OCR
                                        esterno) e la confronta con la grocery_list dell'ultimo
                                        piano del profilo. Versione semplice: elaborazione al
                                        volo, l'immagine non viene mai salvata né persistita.

src/app/piano/[token]/archivio/      — Archivio (nuovo, sola lettura): elenco delle settimane
  page.tsx, [settimana]/page.tsx       passate (una riga `weekly_plans` per settimana, nessuna
                                        tabella nuova) e dettaglio di una settimana scelta, con
                                        le SUE date reali (mai quelle di oggi). Nessuna
                                        interazione: niente scambio pasti, niente chat di
                                        modifica — solo consultazione. Raggiungibile da un link
                                        "Settimane passate" in Profilo (Impostazioni).

src/app/piano/[token]/
  layout.tsx, bottom-nav.tsx, page-header.tsx  — shell condivisa (6 tab: Menu, Spesa, Frigo,
                                                   Andamento, Check-in, Preferiti)
  menu/                — schermata principale: piano settimanale, scambio pasti, preferiti,
                          confronto nutrizionale LARN, box "Modifica il piano" (NL)
  spesa/                — lista della spesa, spunte, "Non l'ho trovato"
  frigo/                — dispensa residua con pallino colorato per urgenza di consumo; banner
                           di scadenza in-app SOLO se il profilo non ha notifiche push attive
                           (notifiche-push.tsx propone di attivarle, solo quando c'è già
                           qualcosa da notificare — mai un prompt proattivo al primo avvio)
  andamento/            — KPI: risparmio vs budget, % settimane senza sprechi, sprechi evitati €
  checkin-form.tsx      — check-in settimanale (seguito il piano? sprecato? spesa reale?) +
                           "Fotografa lo scontrino" (comprime l'immagine lato client prima di
                           inviarla, vedi comprimiImmagine) che confronta coi prezzi stimati e
                           precompila "quanto hai speso" col totale letto
  impostazioni/         — Profilo: riepilogo in sola lettura + pulsante Modifica in fondo
  preferiti/            — lista consultabile dei piatti salvati come preferiti
  push-actions.ts       — server action salvaPushSubscription()/rimuoviPushSubscription()
  actions.ts            — server action scambiaPasti() + setModalita()

src/components/supermercato-selector.tsx — componente condiviso di scelta supermercato,
  riusato in Onboarding, Profilo (Impostazioni) e Check-in: stessa lista
  (SUPERMERCATO_OPTIONS) e stesso stile pillola ovunque, nessuna duplicazione.

src/lib/settimana.ts — anche la chiave stabile del giorno nel Menu/Archivio: etichettaGiorno()
  deriva SEMPRE la data reale dalla `settimana` della riga weekly_plans in questione (mai da
  "oggi"), mai dall'ordine/contenuto dei pasti — vedi "Giorno identificato da nome fisso + data
  derivata, mai da un indice" più sotto.

public/sw.js — service worker minimo, solo per le notifiche push (nessuna cache offline).
src/app/manifest.ts — web manifest, richiesto perché il service worker possa registrarsi.
```

## Pattern ricorrenti da rispettare

- **Validazione di sicurezza centralizzata**: `validaGiorni` in `piano-validazione.ts` è l'UNICO
  punto che applica la sicurezza glutine. Ogni nuova funzionalità che tocca il piano deve
  richiamarlo, mai duplicare la logica.
- **Server action, non API route**, per le mutazioni semplici legate a un token (vedi
  `actions.ts`, `checkin-actions.ts`, `feedback-actions.ts`, `preferiti-actions.ts`): pattern
  `"use server"` → `createAdminClient()` → lookup `profiles` by `link_token` → query. Non fidarsi
  mai di un id mandato dal client quando si può ricavare dal token.
  Un esempio di questo pattern applicato alla sicurezza: lo scambio pasti (`scambiaPasti`) riceve
  dal client solo le **coordinate** (giorno/indice), mai il contenuto del pasto — lo scambio vero
  avviene lato server sui dati già salvati, così il client non può mai iniettare contenuto nuovo.
- **Aggiornamento ottimistico** per le azioni rapide (spunte spesa, preferiti): aggiorna lo stato
  locale subito, chiama il server action, fai rollback se torna un errore.
- **Nessuna influenza sul motore AI senza che sia esplicitamente richiesto.** "Preferiti" è nato
  deliberatamente come sola lettura, nessun collegamento al motore ("versione semplice" richiesta
  esplicitamente) — poi esteso, su richiesta esplicita successiva, SOLO in modalità Scoperta (vedi
  "Preferiti che influenzano Scoperta" più sotto): il principio resta che nessuna funzionalità
  tocca il motore senza che sia stato chiesto, non che Preferiti sia per sempre sola lettura.
- **Splice deterministico, non istruzione all'AI, quando serve riusare un dato esatto già noto**:
  quando l'obiettivo è includere QUALCOSA DI GIÀ NOTO per intero (es. un piatto salvato nei
  Preferiti, istantanea completa di ingredienti/nutrizione/preparazione), si sostituisce
  direttamente nel piano generato invece di chiedere all'AI di "includere questo piatto" nel
  prompt — più affidabile, e il pasto resta esattamente quello salvato, non una reinterpretazione
  del modello. Va fatto DOPO `adattaEntroBudget`, non prima: l'AI che riduce il costo rivede
  liberamente tutti i pasti e potrebbe alterare anche questo se fosse già presente in quel
  passaggio (bug corretto nella sessione "Scenari multipli di budget" — il codice precedente lo
  inseriva prima). Dopo lo splice va ripetuto `validaGiorni` (il pasto appena inserito potrebbe
  non essere mai stato controllato con le restrizioni ATTUALI) e ricalcolato `buildGroceryList`
  (il suo costo non ha partecipato all'ottimizzazione budget). Vedi `includiFavoritoNelPiano` in
  `preferiti-scoperta.ts` e come viene usata in `generate/route.ts`.
- **Stime esplicitamente etichettate come tali** nella UI quando non sono dati precisi (budget
  stimato, confronto LARN, sprechi evitati €) — mai presentare una stima come un dato esatto.
- **Supermercato: due significati diversi, mai confusi.** In Onboarding/Profilo, `profile.supermercato`
  è solo il riferimento per tarare la fascia prezzo statica (`fasciaDaSupermercato` in grocery.ts) —
  non raggiunge mai il prompt AI (vedi `buildContestoProfilo` in claude.ts). Nel Check-in,
  `retailer_usato` è il negozio **davvero** usato quella settimana e può differire dal riferimento:
  alimenta `fattoreCalibrazione` (calibrazione-prezzi.ts), che confronta `spesa_reale`/`budget_stimato`
  solo sui check-in dove il retailer coincide col supermercato di riferimento interrogato — mai mescolare
  dati di retailer diversi nella stessa media.
- **"Learning loop" derivato, non AI**: ogni correzione imparata dai dati storici (es. il fattore di
  calibrazione prezzi) è una funzione pura e deterministica su dati già raccolti, con soglia minima di
  campioni e range di clamping per non farsi distorcere da un singolo valore anomalo — stesso spirito
  di `sprechi-evitati.ts` e `varieta-giorno.ts`, niente nuove chiamate Claude per queste stime.
- **Generare ≠ salvare, quando l'utente deve prima scegliere.** Introdotto con "Scenari multipli di
  budget": `/api/piano/generate` può restituire più proposte SENZA scrivere nulla (niente
  `weekly_plans`, niente consumo dispensa, niente rotazione Preferiti) — qualunque effetto
  collaterale di una generazione che potrebbe essere scartata va rimandato a un secondo endpoint
  dedicato (`/api/piano/conferma`), chiamato solo quando l'utente conferma davvero. Quel secondo
  endpoint è anche la prima volta che un piano arriva "echeggiato" dal client invece che generato
  da Claude in quella stessa richiesta: non fidarsi dei valori derivati (lista della spesa, consumi
  dispensa) che il client rimanda indietro, RICALCOLARLI sempre lato server da `giorni` (validato
  con `MealPlanSchema.safeParse` prima di tutto) — fidarsi solo del contenuto dei pasti in sé, già
  scelto dall'utente tra alternative mostrate, mai modificato a mano.
- **Permesso del browser (notifiche, geolocalizzazione, ecc.) richiesto solo al primo utilizzo
  utile, mai proattivamente.** `notifiche-push.tsx` è montato dal chiamante SOLO quando c'è già
  qualcosa da notificare (vedi `frigo/page.tsx`) — non all'avvio dell'app — e al suo interno
  chiama `Notification.requestPermission()` SOLO in risposta a un click esplicito su "Attiva
  notifiche", mai automaticamente in un effect al mount (i browser lo scoraggiano comunque). Se il
  permesso è già `"denied"`, non mostra nulla; se è già `"granted"` (dato in una sessione
  precedente), si sottoscrive silenziosamente senza richiederlo di nuovo.
- **Canale push attivo sostituisce il banner in-app corrispondente, non lo affianca.** Il banner
  di fallback (`frigo/page.tsx`) si mostra solo se il profilo non ha nessuna `push_subscriptions`
  attiva — altrimenti l'utente viene avvisato comunque, anche senza aprire l'app, e il banner
  ridondante sparisce. Controllo lato server (conta le sottoscrizioni), non con `localStorage`: se
  l'utente ha attivato le notifiche su un dispositivo, il banner sparisce ovunque, non solo lì.
- **Memoria conversazionale limitata, non l'intera cronologia.** `modificaPiano` riceve al
  massimo le ultime `CRONOLOGIA_MAX` (5) richieste precedenti su quel piano come testo breve
  ("richiesta" → "applicata"/"rifiutata"), non l'intero scambio o le versioni passate del piano —
  basta per risolvere un riferimento implicito ("anche lì", "idem per cena") senza far crescere il
  costo per chiamata in modo illimitato man mano che la conversazione si allunga. Il limite è una
  costante nella route (`/api/piano/modifica`), non nel prompt stesso.
- **Costo per chiamata monitorato alla fonte, non ricostruito altrove.** `calcolaCostoUsd` (in
  `costo-ai.ts`) legge `response.usage` — già restituito dalla stessa chiamata, nessuna chiamata
  in più per saperlo — e il risultato si logga in console nello stesso momento in cui la chiamata
  avviene, non ricalcolato in un passaggio successivo. Applicato a `modificaPiano` (anche salvato
  su riga, vedi `modifica_messaggi.costo_stimato_usd`) e a `confrontaScontrino`; `generateMealPlan`,
  `adattaBudget` e `regeneratePasto` non hanno ancora questo monitoraggio — estendilo se richiesto
  esplicitamente, stesso principio delle altre funzionalità "non attive finché non è chiesto".
- **OCR via vision di Claude, mai un servizio OCR esterno.** `confrontaScontrino` manda la foto
  dello scontrino direttamente come content block `image` nella stessa chiamata che fa anche il
  confronto semantico con la lista della spesa (nomi abbreviati/diversi, es. "POLLO PETTO" vs
  "Petto di pollo" — un matching per stringa esatta fallirebbe quasi sempre su scontrini reali).
  Nessuna persistenza: l'immagine e il risultato del confronto esistono solo per la singola
  richiesta, coerente con "versione semplice" per una prima iterazione di una funzionalità nuova
  (stesso approccio usato per Preferiti all'inizio). Il client ridimensiona/ricomprime sempre la
  foto prima di inviarla (`comprimiImmagine` in `checkin-form.tsx`, max 1500px, JPEG qualità 0.8)
  — sia per restare sotto i limiti di corpo richiesta sia perché i token di visione scalano con
  la risoluzione dell'immagine.
- **Prompt composti da moduli dichiarati esplicitamente, stesso meccanismo one-shot di sempre.**
  `componiIstruzioni([...])` in `claude.ts` sostituisce la concatenazione a mano (`A + " " + B +
  " " + C`) con una lista esplicita per funzione — decisione presa dopo che l'uso reale di questa
  sessione ha reso evidente quali moduli servono dove (es. `ISTRUZIONI_INGREDIENTI`/`NUTRIZIONE`/
  `PREPARAZIONE` sempre, `ISTRUZIONE_VARIETA`/`BATCH_COOKING` solo nelle chiamate che generano/
  rivedono l'intero piano). **Non** è stato introdotto il tool-calling reale dell'API Anthropic
  (nessun loop multi-turno, nessuna chiamata agentica a strumenti): resta una singola chiamata con
  output strutturato per funzione, identica affidabilità/latenza di prima — scelta deliberata,
  discussa con l'utente prima di procedere, per non rischiare un motore già affidabile e testato.
  Se in futuro serve davvero il tool-calling reale (Claude che decide a runtime quali capacità
  invocare), è una richiesta esplicita a parte, non implicita in "tool-calling completo".
- **Un controllo deterministico va centralizzato dove viene DAVVERO applicato sempre, non
  ripetuto ad ogni chiamante.** Bug corretto in questa sessione: `assicuraVarieta` veniva invocata
  esplicitamente solo dalla route di generazione, MAI dalla route di modifica né dopo un retry
  budget di `adattaBudget` — un piano rivisto per il costo, o una singola modifica, potevano
  reintrodurre un doppione senza che nulla lo intercettasse. Fix: spostata DENTRO
  `adattaEntroBudget` stessa (chiamata sui giorni iniziali e dopo ogni tentativo budget), così
  ogni chiamante la ottiene automaticamente continuando a chiamare solo `adattaEntroBudget` come
  già faceva — nessuna route ha dovuto aggiungere una chiamata esplicita in più.
- **Giorno identificato da nome fisso + data derivata, mai da un indice.** `giorno.giorno`
  (`"Lunedì"`...`"Domenica"`, enum fisso in `GiornoSchema`) è e resta la chiave usata per scambio
  pasti, riferimenti in chat e validazione — NON una data persistita sul singolo giorno. La data
  reale mostrata in UI (`etichettaGiorno` in `settimana.ts`, es. "Gio 15 ott") è sempre *derivata*
  da `(giorno.giorno, settimana)` al momento del render, mai salvata: così resta automaticamente
  stabile sotto scambio pasti (che riassegna solo `pasti[indice]`, mai `giorno.giorno` — vedi
  `scambiaPasti` in `actions.ts`) e sotto una modifica che sostituisce il contenuto di un giorno
  (lo schema impone sempre esattamente 7 giorni con nomi fissi, quindi nessuno può scalare o
  sparire). Per una settimana passata (Archivio), la stessa funzione riceve la `settimana` di
  QUELLA riga `weekly_plans`, mai quella corrente — nessun calcolo rispetto a "oggi". Verificato
  con test espliciti in `menu-view.test.ts` (scambio, sostituzione contenuto) e
  `settimana.test.ts` (settimana passata vs corrente).
- **Nutrizione: CREA/INRAN quando copre TUTTO il piatto, mai mischiata con la stima AI.**
  `nutrizione-crea.ts` ha una tabella statica (fornita dal founder, nessuna chiamata esterna) di
  valori ufficiali per 100g. `calcolaNutrizionePasto` — chiamata da `applicaFonteNutrizione` in
  coda a `validaGiorni`, stesso principio di centralizzazione di `assicuraVarieta` — sostituisce
  `pasto.nutrizione` col dato CREA scalato sulla quantità reale SOLO se ogni ingrediente del
  piatto è sia coperto dalla tabella sia espresso in g/kg (ml/l/pz/confezione non sono
  convertibili senza una densità non fornita); altrimenti l'intero piatto resta la stima AI
  originale, mai un mix dei due. Il match sul nome ingrediente è per **parola intera**, non per
  sottostringa (`cercaValoriCrea`): "fagioli" non deve combaciare con "fagiolini", "mela" non con
  "melanzana" — un rischio concreto con la sottostringa, visto che `"fagiolini".includes("fagioli")
  === true`. Alcune voci hanno anche `esclusioni` (es. "latte di mandorla"/"yogurt greco"/"patate
  dolci"/"burro di arachidi") per non attribuire il profilo nutrizionale di un prodotto animale/
  base a una variante vegetale o a un prodotto diverso che condivide la stessa parola generica.
  L'Aglio è volutamente escluso dalla tabella (valore trovato non attendibile, richiesta esplicita
  del founder) — resta sempre stima AI. In UI, la fonte è mostrata ESPLICITAMENTE accanto ai
  valori di ogni piatto (Menu, Archivio, Preferiti), mai solo in un disclaimer generale: etichetta
  "Fonte: CREA/INRAN - Centro di ricerca Alimenti e Nutrizione" (citazione obbligatoria, non
  facoltativa — `CITAZIONE_CREA`) o "Stima AI". I Preferiti salvano una propria colonna
  `fonte_nutrizione` nello snapshot (nuova migration) — indipendente dal piano live, che la
  ricalcola sempre fresca ogni volta che passa da `validaGiorni`.

## Validazione sicurezza allergeni — a 4 livelli, 4 allergeni (generalizzata di recente)

`src/lib/allergeni-check.ts` (prima `glutine-check.ts`, rinominato quando generalizzato — vedi
voce cronologica dedicata): `categorizzaIngrediente(nome, allergeni)` restituisce una di, per
ciascuno degli allergeni attivi per il profilo (unione per sicurezza: basta che un ingrediente sia
rischioso per UNO degli allergeni richiesti):
- `"verificato"` — certificazione esplicita ("senza glutine", "vegan", "certificato")
- `"informazioni_sufficienti"` — nessun segnale di rischio, o sicuro per natura (es. "pasta di riso")
- `"da_verificare"` — dipende da marca/formulazione (es. dado vegetale/salsa di soia per il
  glutine, pesto/cioccolato per la frutta a guscio, pasta fresca/pane per le uova, salsa worcester
  per pesce/crostacei) — **non blocca** il pasto, solo segnalato per controllo etichetta
- `"non_adatto"` — rischio senza ambiguità (es. farina di frumento/pane/pasta per il glutine,
  mandorle/noci/arachidi per la frutta a guscio, uova/maionese per le uova, salmone/gamberi/cozze
  per pesce e crostacei) — **blocca** il pasto, fa scattare un tentativo di rigenerazione AI
  (`regeneratePasto`, max 2 tentativi, generico: non menziona mai un allergene specifico nel
  prompt, riceve solo l'elenco di nomi ingrediente da evitare)

Allergeni gestiti con questo controllo deterministico: glutine (celiachia), frutta a guscio, uova,
pesce/crostacei — mappati dalle esatte stringhe di `profiles.restrizioni` tramite
`allergeniDalProfilo()`. Le altre restrizioni selezionabili in onboarding (Lattosio, Vegetariano,
Vegano) **non hanno ancora** un controllo deterministico: restano affidate solo al prompt AI,
esattamente come tutte e quattro erano prima di questa generalizzazione.

Il banner nel Menu ("Verifica necessaria" di una volta) distingue rosso/clay ("Non adatto",
rigenerazione fallita) da ambra/honey ("Da verificare", solo da controllare in etichetta) — stesso
comportamento di prima, ora alimentato da più allergeni insieme.

## Ordine cronologico di cosa è stato costruito (PR #16 → #54, tutte mergiate)

Le PR più vecchie (16-31) sono di una sessione precedente: setup iniziale, generazione piano,
fix vari, lista spesa con "Non l'ho trovato"/"Proponine un altro", stagionalità, dispensa.

Questa sessione (dalla PR #32 in poi), in ordine:
1. **#32-35**: rinominato Golden → Groci, redesign completo (palette/nav/6 schermate), fix
   dark-mode mai approvata, allineamento Onboarding al design system
2. **#36-37**: fix larghezza card Menu disallineata, rimosso prezzo dalla card pasto, **fix
   crash Spesa** (causa reale: `ingredientiARischioSettimana` esportata da un modulo `"use
   client"` e chiamata direttamente da un Server Component — errore classico RSC, non un
   problema di dati mancanti come sembrava inizialmente)
3. **#38**: pallino colorato Frigo per urgenza di consumo (rosso/arancione/verde)
4. **#39**: **fix varietà piano generato** — "Ridurre gli sprechi" come obiettivo spingeva l'AI a
   ripetere pochi piatti; aggiunta `ISTRUZIONE_VARIETA` nei prompt + `assicuraVarieta()` come
   controllo deterministico post-generazione
5. **#40**: Profilo come riepilogo in sola lettura + pulsante Modifica
6. **#41**: scambio pasti tra giorni (prima versione, scambio immediato al secondo tocco)
7. **#42**: date reali sulle intestazioni dei giorni nel Menu (solo display, l'identificatore
   interno resta il nome del giorno)
8. **#43**: KPI "Sprechi evitati" in € in Andamento (stima da Frigo + check-in)
9. **#44**: Modifica spostato in fondo al riepilogo Profilo; scambio pasti reso a 3 fasi (arma →
   proponi → conferma esplicita, con controllo conflitti di varietà e suggerimento di un giorno
   alternativo prima di applicare)
10. **#45**: Preferiti (icona cuore, vista dedicata, versione semplice) + **validazione
    sicurezza a 4 livelli** (vedi sopra)
11. **#46**: `HANDOFF.md` iniziale (questo documento)
12. **#47**: dettaglio ingredienti/quantità per singola porzione (scalato su household_size,
    pulsante "Preparazione" per piatto) + priorità batch cooking nel motore (a parità di altre
    priorità, preferisce combinazioni di piatti che condividono ingredienti principali, per
    ridurre costo/spreco)
13. **#48**: data di scadenza stimata per voce del Frigo (`scadenza-frigo.ts`) + banner un
    giorno prima della scadenza
14. **#49**: comportamento del selettore supermercato chiarito/completato — in Onboarding/Profilo
    resta solo riferimento per tarare le stime prezzo (già così, verificato); nel Check-in il
    retailer dichiarato alimenta un vero **learning loop** (`calibrazione-prezzi.ts`, nuovo) che
    corregge le stime prezzo nel tempo in base allo scostamento storico spesa_reale/budget_stimato
    per quel supermercato; componente di selezione unificato (`SupermercatoSelector`) riusato in
    tutti e tre i punti al posto di liste/stili duplicati
15. **#50**: **Obiettivi nutrizionali per pasto** in Profilo (nuova sezione:
    calorie min/max, proteine minime, carboidrati/grassi massimi per pasto, tutti opzionali) —
    diversi dal confronto LARN (automatico, dai dati biometrici, solo informativo): questi sono
    un target esplicito passato al motore come vincolo aggiuntivo, **stessa priorità
    dell'obiettivo generale**, sempre sotto restrizioni alimentari e budget (vedi
    `obiettiviNutrizionaliTesto` in `claude.ts`). Non aggiunto in Onboarding (richiesto solo per
    Profilo), nessuna validazione post-generazione (a differenza del glutine): è un'istruzione nel
    prompt, non un vincolo rigido verificato dopo
16. **#51**: **Preferiti che influenzano Scoperta** — in modalità Scoperta, circa una settimana su
    tre include un piatto dai Preferiti invece di puntare solo a varietà pura
    (`sceglieFavoritoScoperta` in `preferiti-scoperta.ts`), scegliendo sempre quello riproposto
    meno di recente (rotazione, colonna `preferiti.ultima_proposta`) così nessuno si ripete finché
    ce n'è un altro in attesa. Il piatto scelto viene sostituito direttamente nel piano generato
    (non chiesto all'AI nel prompt), così passa dalla stessa sicurezza/varietà di ogni altro
    pasto. Prima eccezione al principio "Preferiti è sola lettura" (vedi Pattern ricorrenti) —
    resta vero che nessuna funzionalità tocca il motore senza che sia stato chiesto esplicitamente
17. **#52**: **Scenari multipli di budget** — `/api/piano/generate`, quando genera
    fresco (non riusa un piano routine), produce TRE scenari ("Risparmio" -20%, "Equilibrato",
    "Più abbondante" +20%, percentuali relative al costo EFFETTIVO dell'equilibrato, non al budget
    nominale) invece di salvare subito un piano solo — ciascuno è un piano generato da zero per
    quel target (piatti/ingredienti diversi, non lo stesso piano ridimensionato), con lo stesso
    eventuale Preferito (Scoperta) per restare confrontabili. Introduce lo split generare/salvare
    (vedi Pattern ricorrenti) e il nuovo `/api/piano/conferma`, che salva solo lo scenario scelto
    dall'utente in Menu (nuova schermata di confronto in `menu-view.tsx`, con "Annulla, mantieni
    il piano attuale" se c'era già un piano). Nello stesso lavoro, **corretto un bug** nella
    feature precedente: `includiFavoritoNelPiano` veniva chiamata PRIMA di `adattaEntroBudget`,
    rischiando che l'AI del retry budget alterasse il Preferito appena inserito — ora va dopo
    (vedi Pattern ricorrenti). `calcolaFattoreCalibrazionePerProfilo` estratta in
    `calibrazione-prezzi.ts`, centralizzando una lettura Supabase finora duplicata in due route
18. **#53**: **Notifiche push vere** — sostituiscono (quando attive) il banner
    in-app di scadenza Frigo. Nuova tabella `push_subscriptions`, nuovo service worker minimo
    (`public/sw.js`, solo push — nessuna cache offline) e manifest (`src/app/manifest.ts`,
    richiesto perché il SW possa registrarsi). `notifiche-push.tsx` propone di attivarle SOLO
    quando c'è già qualcosa da notificare (mai un prompt proattivo all'avvio) e richiede il
    permesso SOLO al click esplicito su "Attiva" (mai in automatico in un effect). Un nuovo
    endpoint cron (`/api/push/notifica-scadenze`, invocato una volta al giorno da Vercel Cron —
    vedi `vercel.json`) controlla ogni profilo sottoscritto e invia la notifica via `web-push`
    (libreria nuova) con chiavi VAPID. **Richiede setup manuale dell'utente**: eseguire la
    migration, generare una coppia di chiavi VAPID (`npx web-push generate-vapid-keys`, già fatto
    una volta in questa sessione — le chiavi sono nel messaggio di chiusura), impostarle come env
    var sia in locale sia su Vercel (vedi `.env.example`), e impostare `CRON_SECRET` (qualunque
    stringa casuale) su Vercel perché il cron possa autenticarsi — senza queste variabili il cron
    fallisce silenziosamente (nessun invio, nessun errore visibile all'utente finale, solo nei log
    Vercel). Non testabile end-to-end in questo sandbox (Supabase irraggiungibile): verificato il
    flusso fino alla chiamata del server action incluso, vedi commit per i dettagli.
19. **#54**: **Chat con memoria conversazionale** — `modificaPiano` riceve ora le
    ultime 5 richieste di modifica fatte su QUESTO piano (testo + esito, non il piano intero),
    per capire riferimenti impliciti come "anche lì" o "idem per cena" (`testoCronologia` in
    `claude.ts`, limite in `/api/piano/modifica/route.ts` — vedi Pattern ricorrenti). Nuova
    tabella `modifica_messaggi` (weekly_plan_id, messaggio, esito, token, costo) sia per questa
    memoria sia per il monitoraggio costo: ogni chiamata a `modificaPiano` ora calcola e
    restituisce `costoStimatoUsd` (`src/lib/costo-ai.ts`, prezzi $/1M token per modello — solo
    `claude-sonnet-5-5`/`claude-opus-5-5`, aggiorna la tabella se cambia `ANTHROPIC_MODEL`),
    loggato in console e salvato su riga.
20. **(questa sessione)**: **Foto scontrino + OCR** — nel Check-in, "Fotografa lo scontrino"
    (`checkin-form.tsx`) legge la foto via vision di Claude (nessun servizio OCR esterno, vedi
    Pattern ricorrenti) e la confronta semanticamente con la `grocery_list` dell'ultimo piano
    (`confrontaScontrino` in `claude.ts`, nuovo endpoint `/api/scontrino/estrai`): per ogni
    articolo della lista dice se è stato trovato sullo scontrino e a che prezzo, più gli eventuali
    prodotti extra non previsti. Il totale letto precompila "quanto hai speso davvero" (resta
    modificabile). Versione semplice, nessuna persistenza: immagine e risultato esistono solo per
    la singola richiesta. Stesso monitoraggio costo di `modificaPiano` (vedi sopra), non salvato
    su riga in questo caso (nessuna tabella dedicata, solo log console). Nella stessa sessione,
    aggiunte a `BACKLOG.md` due note dal founder non ancora implementate: **Mappa supermercati**
    (se costruita, va limitata a supermercati con assortimento senza glutine confermato dagli
    utenti nel tempo) e **Condivisione piano famiglia** (esplicitamente bloccata finché l'app non
    ha un vero sistema di login) — nessuna delle due è stata costruita, solo documentate come
    vincoli/blocchi per quando (se) verranno affrontate.
21. **(questa sessione)**: **Motore AI: prompt composti da moduli espliciti + fix varietà** —
    quarta richiesta del batch ("tool-calling completo"), chiarita in chat: NON tool-calling reale
    dell'API Anthropic (nessun loop multi-turno), ma modularizzazione della composizione del
    prompt. Nuovo `componiIstruzioni([...])` in `claude.ts` sostituisce la concatenazione a mano;
    ogni funzione (`generateMealPlan`, `modificaPiano`, `adattaBudget`, `regeneratePasto`)
    dichiara esplicitamente i propri moduli (vedi Pattern ricorrenti sopra per l'elenco). Bug
    corretto nel farlo: `modificaPiano` non applicava mai `assicuraVarieta`, a differenza di
    `generateMealPlan` — risolto centralizzando il controllo DENTRO `adattaEntroBudget` (sui
    giorni iniziali e dopo ogni retry budget), correggendo anche un gap analogo non notato nel
    flusso di generazione stesso. Nessuna route ha dovuto cambiare tranne `generate/route.ts`
    (rimossa la chiamata a `assicuraVarieta` ormai ridondante). Stessa PR #55 della voce
    precedente (foto scontrino), unita perché pushata prima del merge.
22. **(questa sessione)**: **Giorni del Menu identificati per data reale, non per indice** +
    **Archivio (nuovo)**. Verificato prima di tutto (il founder l'aveva chiesto esplicitamente)
    che la chiave di un giorno è già il nome fisso (`"Lunedì"`...), mai un indice numerico, e che
    scambio pasti/modifica chat già preservano la data per costruzione (vedi "Giorno identificato
    da nome fisso..." in Pattern ricorrenti) — nessun bug da correggere lì. Cambiato solo il
    *formato* dell'etichetta in `etichettaGiorno` (`settimana.ts`): da "Lunedì 6 ottobre" per
    intero a "Gio 15 ott" abbreviato, su richiesta esplicita. Nuova schermata **Archivio**
    (`src/app/piano/[token]/archivio/`, sola lettura, nessuna tabella nuova — riusa le righe
    `weekly_plans` già esistenti) per aprire una settimana passata e vederne le date reali di
    allora; raggiungibile da un link in Profilo (Impostazioni), non in bottom nav (fissa a 6 tab).
    **Non implementato, deliberatamente, e annotato in `BACKLOG.md`**: uno stato dedicato "pasto
    fuori/vuoto" — oggi è solo un esempio di testo nella chat di modifica libera, nessuna
    marcatura speciale nello schema; costruirlo è lavoro separato (schema + validazione + UI), non
    implicito nella sola identificazione per data.
23. **(questa sessione)**: **Nutrizione: fonte CREA/INRAN vs stima AI**. Nuova tabella statica
    `nutrizione-crea.ts` (30 alimenti, valori ufficiali per 100g forniti dal founder) e
    `calcolaNutrizionePasto`, applicata da `applicaFonteNutrizione` in coda a `validaGiorni` (ogni
    punto che tocca il piano la eredita gratis, stesso principio di `assicuraVarieta`): un piatto
    usa il dato CREA SOLO se ogni ingrediente è coperto ed espresso in g/kg, altrimenti resta
    stima AI, mai mischiate. Match per parola intera con `esclusioni` mirate (vedi Pattern
    ricorrenti) per evitare falsi positivi (fagiolini/fagioli, mela/melanzana, latte vegetale/
    latte vaccino, ecc.). UI: etichetta "Fonte: CREA/INRAN - Centro di ricerca Alimenti e
    Nutrizione" o "Stima AI" accanto a ogni piatto in Menu, Archivio e Preferiti (non solo un
    disclaimer generale). Nuova colonna `preferiti.fonte_nutrizione` (migration
    `2026-10-13_add_fonte_nutrizione_preferiti.sql`, **da eseguire a mano sul Supabase di
    produzione**) per lo snapshot dei Preferiti. Nessuna modifica alla generazione del piano né
    alla validazione glutine.
24. **(questa sessione)**: **Pass di verifica su 28 comportamenti già costruiti** (non nuove
    feature) — testati uno a uno, due bug reali trovati e corretti:
    - **Onboarding**: solo lo step 0 (nome+restrizioni) bloccava "Avanti" se mancante; i passi
      "quante persone", "obiettivo" e "tempo per cucinare" si potevano saltare del tutto,
      salvando valori di fallback in silenzio. Aggiunta validazione anche lì (`onboarding/page.tsx`,
      `canAdvance`). Budget, supermercato e dati biometrici restano senza validazione, come
      dichiarato esplicitamente nel loro stesso testo in UI ("opzionale"/"indicativo"/"facoltativo").
    - **Pallino colorato urgenza Frigo**: era statico per categoria (`coloreScadenza`, rimossa) —
      un fresco mostrava sempre rosso dal giorno dell'acquisto alla scadenza, mai arancione/verde
      nel mentre. Sostituito con `coloreUrgenza(giorni)` in `scadenza-frigo.ts`, che usa i giorni
      REALI rimanenti (rosso ≤1, arancione ≤3, verde oltre o non tracciabile).
    Tutti gli altri 26 punti erano già corretti (verificati via codice + test automatici
    esistenti/nuovi, nessuna modifica necessaria). **Non verificabile dal vivo in questa sessione**:
    la chiave `ANTHROPIC_API_KEY` in uso ha credito esaurito ("credit balance too low") — nessuno
    smoke test reale è girato, quindi i comportamenti che dipendono dalla qualità di una
    generazione AI vera (obiettivi nutrizionali rispettati, batch cooking, scenari budget
    davvero diversi, memoria conversazionale multi-turno, OCR scontrino) sono confermati solo a
    livello di logica/prompt/test con risposte mockate, non con una chiamata reale. **Se la stessa
    chiave è usata in produzione, l'app probabilmente non riesce a generare né modificare piani
    in questo momento** — verificare il credito su console.anthropic.com prima di qualunque altra
    indagine se un utente segnala che "genera piano" non funziona.
25. **(questa sessione)**: **follow-up con chiave ricaricata** — i punti lasciati "non
    verificabili" sopra sono stati ritestati dal vivo (budget ridotto, ~4 euro), riusando gli
    stessi output tra più controlli invece di una generazione per singolo test (vedi riepilogo
    dato in chat per i dettagli numerici). Esito: **obiettivi nutrizionali per pasto** rispettati
    senza violare restrizioni, **batch cooking** confermato (ingredienti condivisi tra più piatti),
    **scenari budget** davvero diversi tra loro (overlap minimo), **memoria conversazionale** con
    riferimento implicito confermata su un test mirato pulito (stesso incremento applicato
    coerentemente a un giorno diverso), **OCR scontrino** (su uno scontrino finto ma plausibile,
    generato con Playwright, contenente articoli reali dalla lista della spesa) corretto al 100%:
    totale esatto, matching semantico anche con nomi abbreviati/diversi, articoli non presenti
    segnalati come tali, articoli extra isolati senza abbinamenti forzati. **Due comportamenti
    reali diversi dalle attese**, annotati in `BACKLOG.md` e lasciati così su richiesta esplicita
    del founder (non corretti): "giovedì mangio fuori" viene **rifiutato** da `modificaPiano`
    (`modificaApplicata: false`, nessun pasto rimosso) invece di sparire dal piano; "ho già
    comprato [ingrediente]" risponde `modificaApplicata: true` ma l'ingrediente resta comunque
    nella lista della spesa ricostruita. **Non verificabile neanche stavolta**: l'aggiornamento
    vero della calibrazione prezzi dopo un check-in (richiede scrivere/leggere `checkins` su
    Supabase, irraggiungibile da questo sandbox) e la persistenza degli scenari budget dopo un
    cambio tab nel browser reale (nessun fix del genere trovato nel codice).
26. **(questa sessione)**: **Validazione sicurezza generalizzata a 4 allergeni** (prima solo
    glutine). Verifica preliminare (come richiesto, prima di scrivere codice): la selezione
    restrizioni in onboarding era **già** un multi-select generico (`RESTRIZIONI_OPTIONS`) e
    includeva **già** "Frutta a guscio"/"Uova"/"Pesce/Crostacei" come opzioni — nulla da aggiungere
    in UI. La validazione a 4 livelli invece era scritta specificamente per il glutine (liste di
    parole chiave hardcoded, nessun parametro "quale allergene"); `regeneratePasto` era già
    completamente generico (mai la parola "glutine" nel suo prompt). Nessun campo ingrediente
    dedicato per gli allergeni, ma non serve: lo stesso meccanismo a parole chiave sul nome
    dell'ingrediente già usato per il glutine si estende naturalmente, nessun gap bloccante.
    **Rinominato** `glutine-check.ts` → `allergeni-check.ts`: nuovo tipo `Allergene`, una
    `RegoleAllergene` (4 liste di parole chiave) per ciascuno dei 4 allergeni,
    `allergeniDalProfilo()` mappa le restrizioni esatte del profilo agli allergeni gestiti,
    `categorizzaIngrediente`/`ingredientiNonAdatti`/`ingredientiDaVerificare`/
    `ingredientiDaSegnalare` ora accettano `Allergene[]` invece di operare implicitamente sul
    glutine — per un profilo con più restrizioni attive, un ingrediente rischioso per UNO
    qualsiasi degli allergeni richiesti blocca/segnala il pasto (unione per sicurezza, mai la
    media o il livello più permissivo). `piano-validazione.ts` aggiornato di conseguenza
    (`richiedeControlloGlutine` booleano → `allergeniAttivi: Allergene[]`), stessa identica
    struttura del ciclo di rigenerazione, nessun'altra modifica. Bug trovato e corretto durante i
    test: i qualificatori "vegano"/"vegetariano" non matchavano le forme declinate per genere
    ("maionese **vegana**" non conteneva la sottostringa esatta "vegano") — corretti in prefissi
    "vegan"/"vegetarian". Nessuna modifica alla generazione del piano o alla UI.
27. **(questa sessione)**: **Colazione aggiunta al piano settimanale** (prima solo pranzo+cena).
    Confermata l'assunzione di partenza senza fermarsi: colazione fissa generata per tutti, non
    opzionale in onboarding — la struttura ad array a lunghezza fissa è già il pattern esistente
    per pranzo/cena, estenderla a 3 è il percorso più semplice e coerente, nessun vincolo
    architetturale reale la rende sconsigliabile. Verifica preliminare (come richiesto): il numero
    di pasti era hardcoded in un solo punto isolato, lo zod schema in `claude.ts`
    (`PastoSchema.tipo` enum + `GiornoSchema.pasti.length(2)`), più i prompt testuali nelle 4
    funzioni che generano/modificano il piano (`generateMealPlan`, `modificaPiano`, `adattaBudget`,
    `regeneratePasto`) — non sparso in moduli diversi. `piano-validazione.ts` e `grocery.ts` erano
    **già** completamente generici (iterano `giorni[].pasti` senza assumere quanti sono), nessuna
    modifica necessaria lì: eredita automaticamente la garanzia di sicurezza/batch
    cooking/varietà/lista spesa per il terzo pasto. **Due bug reali trovati** durante la verifica
    (non introdotti da questa modifica, pre-esistenti ma silenziosi finché ogni giorno aveva
    esattamente 2 pasti): (1) `varieta-giorno.ts` aveva `if (pasti.length !== 2) return [];` —
    con 3 pasti al giorno il controllo "stesso ingrediente principale ripetuto nello stesso
    giorno" (usato prima di uno scambio pasti) smetteva di funzionare silenziosamente per
    QUALUNQUE giorno, mai più un conflitto rilevato. Riscritto in modo generico (conta, per
    ingrediente principale, in quanti pasti DISTINTI del giorno compare, qualunque sia N).
    (2) Tre punti UI avevano `pasto.tipo === "pranzo" ? "Pranzo" : "Cena"` (`menu-view.tsx`,
    `preferiti-view.tsx`, `archivio/[settimana]/page.tsx`): con la colazione questo ternario
    binario l'avrebbe etichettata "Cena" per errore. Sostituiti con una mappa
    `ETICHETTA_TIPO_PASTO` a 3 voci in ciascun file. **Target nutrizionali per pasto**: il valore
    oggi impostato dall'utente per pranzo/cena viene trattato come "metà di un totale giornaliero
    implicito" e ridistribuito 25% colazione / 35% pranzo / 40% cena (`FRAZIONE_OBIETTIVO_PER_PASTO`
    in `claude.ts`, funzione `scalaObiettivi`) — scelto così il totale giornaliero resta invariato
    aggiungendo un pasto, invece di applicare lo stesso valore assoluto a tutti e 3 (che avrebbe
    alzato il target giornaliero del 50% senza che l'utente lo chiedesse). `buildContestoProfilo`
    accetta ora un `tipoPasto` opzionale: generazione settimanale/modifica/budget elencano tutti e
    3 i target nel prompt, `regeneratePasto` (un solo pasto alla volta) passa solo quello
    pertinente. Aggiunta istruzione `ISTRUZIONI_COLAZIONE` (piatti tipici da colazione, non una
    "variante ridotta" di pranzo/cena) alle 4 funzioni AI. **Preferiti**: tipo esteso a
    `"colazione" | "pranzo" | "cena"` in `preferiti-scoperta.ts` e `preferiti-actions.ts` — la
    logica di sostituzione/rotazione era già generica (match per tipo via `findIndex`), nessun
    altro cambio lì. **Richiede una migration manuale su Supabase** (non eseguita da questa
    sessione, sandbox senza rete verso Supabase):
    `supabase/migrations/2026-10-15_add_colazione_tipo_preferiti.sql` aggiorna il CHECK constraint
    di `preferiti.tipo` per accettare anche `'colazione'` — senza, salvare un preferito di
    colazione fallisce silenziosamente lato server action. Test: 2 bug fix coperti da nuovi test
    mirati con 3 pasti/giorno in `varieta-giorno.test.ts` e `piano-validazione.test.ts`
    (`assicuraVarieta`), nuovi test in `claude.test.ts` per l'istruzione colazione e la
    ridistribuzione 25/35/40 nel prompt, `claude.smoke.test.ts` aggiornato (lunghezza pasti
    2→3, "14"→"21" ricette) ma non eseguito (nessun credito API disponibile in questa sessione).
    Verificato visivamente via `previewtmp` + Playwright che il Menu etichetta correttamente
    Colazione/Pranzo/Cena. **Non toccato**: `piano-esempio.ts` (fixture di test condivisa) resta
    a 2 pasti/giorno di proposito — i test che la usano verificano logica generica che non dipende
    dal conteggio pasti; solo i nuovi test colazione-specifici costruiscono i propri dati a 3
    pasti. Nota per un prossimo smoke test reale: i test `modificaPiano`/`adattaBudget` in
    `claude.smoke.test.ts` passano ancora questa fixture a 2 pasti/giorno come input a una API che
    ora si aspetta/richiede 3 pasti fissi nel prompt — comportamento dell'AI reale in quel caso
    non verificato, da osservare alla prossima sessione con credito disponibile.
28. **(questa sessione)**: **Restyle visivo completo: palette verde → crema/terracotta** (logica e
    funzionalità invariate, come richiesto esplicitamente). Nuovi token in `globals.css`: `--bg`
    (#F3E8D9, sfondo pagina, prima era di fatto il quasi-bianco `--paper`), `--paper` (#FBFAF6,
    invariato, ora usato per superfici/card/pannelli — ha sostituito **tutte** le ~37 occorrenze
    di `--panel`, il vecchio sage #ECF3E0, rimosso del tutto), `--ink` (#1C1B17, solo testo, mai
    più riempimento bottoni), `--accent` (#C4713E terracotta, solo bordi/puntini/link/icone di
    dettaglio — NON più riempimento bottoni), **nuovo** `--dark` (#7A3B22, riempimento bottoni
    primari/badge/chip-checkbox-radio selezionati/cuori attivi, sempre con `--dark-fill-text`
    bianco — ha sostituito la combinazione `bg-accent`+`text-accent-fill-text` usata ovunque
    prima), **nuovo** `--tan-soft` (#F0DCC4, box informativi neutri, applicato al disclaimer LARN
    nel Menu). `--clay`/`--honey` (rischio glutine/attenzione) lasciati **invariati** di proposito,
    non fanno parte del restyle. **Font**: aggiunti Jost (corpo/UI, sostituisce Geist Sans),
    Caveat bold (titoli pagina nell'header, ~28px — ridotto da 30px per un problema di clipping,
    vedi sotto), Caveat Brush (SOLO il logo "Groci", mai usato altrove) via `next/font/google` in
    `layout.tsx`. **Logo**: era un'immagine PNG (`/logo.png`) mostrata solo nel Menu; ora è un
    componente testuale (`src/components/logo.tsx`, Caveat Brush, `rotate(-3deg)`, colore ink)
    mostrato centrato (24px) nell'header di OGNI schermata tranne l'onboarding (dove resta grande,
    78px, colore ink — non terracotta). `logo.png` resta solo come icona PWA in `manifest.ts`,
    non più nell'UI. **Header** (`page-header.tsx`) riscritto a 3 colonne `[1fr_auto_1fr]`: titolo
    pagina (Caveat) o freccia indietro a sinistra, logo sempre perfettamente centrato al centro
    (grid asimmetrica apposta, non 3 terzi uguali — il logo resta centrato qualunque sia la
    lunghezza del titolo), profilo a destra. Aggiunto un `backHref` opzionale (nuovo, prima non
    esisteva alcun back-button) — usato solo in `archivio/[settimana]` per tornare a `archivio`,
    unico caso di pagina-dettaglio-sotto-una-lista nell'app. **Bug di rendering trovato e
    corretto**: con `overflow-hidden` (truncate) attivo su un titolo Caveat che in realtà
    CI STA nello spazio disponibile, il carattere finale veniva comunque tagliato — non è un
    overflow reale ma l'"inchiostro" del font corsivo che eccede leggermente il suo box di
    metrica (overshoot tipico dei font corsivi/italici), tagliato dall'`overflow:hidden` anche se
    `scrollWidth === width`. Risolto con un piccolo `padding-right` sul titolo, non rimuovendo il
    truncate (che resta utile come rete di sicurezza per titoli davvero troppo lunghi). **Icone**:
    nuove icone lineari stroke 1.8px colore dark per le 8 opzioni di `RESTRIZIONI_OPTIONS`
    (`restrizione-icon.tsx`, usate in onboarding E impostazioni-form — prima non c'era alcuna
    icona, solo testo) e per il reparto di ogni ingrediente nel dettaglio piatto del Menu
    (`reparto-icon.tsx`, 7 icone per i 7 reparti). La lista della spesa NON è stata toccata (resta
    testo semplice, nessuna emoji esisteva già da aggiungere/rimuovere — l'istruzione "lascia pure
    le emoji colorate" è stata letta come "non applicarci il nuovo stile icone lineari", non come
    "costruisci un sistema di emoji per prodotto" che non esisteva). **Bottoni/badge**: ogni
    combinazione `bg-accent`+`text-accent-fill-text` (CTA, badge, chip/checkbox selezionati, cuori
    attivi) convertita a `bg-dark`+`text-dark-fill-text` con un sed scoped per riga (non un
    replace cieco: i puntini/dot decorativi e la barra di progresso in onboarding sono rimasti
    `bg-accent`, coerente con "accent = decorativo, dark = riempimento azione"). Il badge
    percentuale sugli scenari budget (prima testo muto `text-ink/50`) è diventato un vero badge
    `bg-dark`/`text-dark-fill-text` pillola, come richiesto esplicitamente. **Bordo di selezione
    rimosso** sulla card del pasto selezionato per lo scambio (`ring-2 ring-accent` → nessun
    bordo, lo stato si vede già dall'icona scambio che diventa `bg-dark`) — le card scenario non
    avevano mai avuto un bordo di selezione nel codice (nulla da rimuovere lì, l'istruzione era
    presumibilmente preventiva). **Scelta scenario**: "Scegli il piano" spostato fuori
    dall'header, sotto, in Jost normale (non Caveat), con "Settimana del..." come riga separata
    sotto di lui — l'header in quello stato ora non mostra più il sottotitolo "Ciao {nome}...".
    **Check-in**: `SupermercatoSelector` (componente condiviso con onboarding/impostazioni) passato
    da `flex flex-wrap` a `grid grid-cols-4` con una nuova variante `compact` di `Pill` — 7
    opzioni si dispongono automaticamente 4+3 su due righe fisse (nessuna logica ad-hoc necessaria,
    la griglia a 4 colonne lo fa da sola). Applicato a tutti e tre i punti che usano il componente
    condiviso, non solo al Check-in, per coerenza. **Residuo palette verde trovato e corretto**:
    `manifest.ts` aveva ancora `theme_color`/`background_color` hardcoded ai vecchi valori
    (#425a30 verde, #fbfbf6) — aggiornati a #f3e8d9. Verificato con `npm test`/`lint`/`build`
    (tutti puliti, nessuna modifica di logica) e visivamente via `previewtmp` + Playwright su 4
    schermate chiave (onboarding con lista restrizioni+icone, header title/back-arrow, scelta
    scenario con badge, Check-in con griglia supermercati) prima di rimuovere `previewtmp`.
    **Discrepanze trovate rispetto a quanto il founder credeva fosse già nel codice** (nessuna
    bloccante, agite comunque secondo lo spirito della richiesta): Jost non era già il font del
    corpo (era Geist Sans, sostituito ora); non esisteva alcuna emoji/icona nella lista della spesa
    né altrove da "lasciare" o "sostituire" (icone aggiunte ex novo solo dove esplicitamente
    richiesto); il vecchio sfondo pagina non era letteralmente verde (`--paper`, quasi bianco) —
    il vecchio verde (`--panel`, ECF3E0) era usato per superfici secondarie, non per lo sfondo
    pagina vero e proprio; mappato comunque sul nuovo `--bg` per intento (il token che sostituisce
    "lo sfondo che si vede ovunque"), non per corrispondenza letterale col CSS precedente.
29. **(questa sessione)**: **3 task diagnostici/fix su richiesta esplicita "zero chiamate AI reali"**
    (credito esaurito) — solo lettura codice, ragionamento statico, test con AI simulata. Nessuna
    chiamata reale in nessuno dei tre task.
    - **Task 1 — "ho già comprato [ingrediente]" non lo toglie dalla lista spesa**: l'ipotesi
      iniziale (bug nel ricalcolo deterministico della lista, legato a ingredienti condivisi tra
      piatti) è stata **esclusa**: `buildGroceryList` aggrega correttamente, confermato con 2
      nuovi test in `claude.test.ts` che simulano l'AI (mockParse) a modificare un solo piatto su
      due che condividono "Petto di pollo" — la lista riflette correttamente il fabbisogno
      residuo (400g, non 0 né 700g), comportamento corretto non un bug. Causa reale spostata a
      monte, nel prompt di `modificaPiano`: nessuna istruzione a cercare l'ingrediente nominato in
      TUTTI i 7 giorni prima di questa sessione. **Fix applicato** (non verificabile senza una
      chiamata reale): aggiunta istruzione esplicita in `claude.ts`.
    - **Task 2 — verifica (senza esecuzione) del fix di parallelizzazione su "Genera piano"**:
      confermato via lettura codice che la parallelizzazione C'È (Risparmio+Abbondante con
      `Promise.allSettled` in `route.ts`, rigenerazione multi-pasto con `Promise.all` in
      `piano-validazione.ts`) — ma risale a commit del 2-7 ottobre, non del 14 come il founder
      credeva (quella data è probabilmente la verifica dal vivo, non la scrittura del fix).
      Limite strutturale non risolto dalla parallelizzazione: lo scenario Equilibrato gira sempre
      per primo e in sequenza (gli altri due dipendono dal suo costo reale) — dal timing reale
      misurato il 15 ottobre in questa stessa sessione, Equilibrato da solo impiega 157.8s, già
      oltre il limite Hobby di Vercel. Nessuna modifica al codice in questo task, solo verifica.
    - **Task 3 — "giovedì mangio fuori" rifiutato dall'AI**: diagnosi confermata (non una novità,
      già in BACKLOG dal 13-14 ottobre): lo schema Zod non ha campi nullable, l'AI non può
      rappresentare uno slot vuoto e non può né aggiungere né togliere pasti (vincolo esplicito
      nel prompt), quindi rifiuta piuttosto che inventare un piatto falso. **Fix applicato** (non
      verificato dal vivo): invece di un nuovo campo schema (lavoro ampio, rimandato), una
      convenzione via prompt — `ingredienti: []`, `nutrizione` a 0, `preparazione: []`, nome
      descrittivo — è già valida contro lo schema attuale (nessun campo richiede un minimo).
      Aggiunta anche un'esenzione in `assicuraVarieta` (`piano-validazione.ts`): un pasto a
      ingredienti vuoti non conta più come doppione anche se il nome placeholder si ripete nella
      settimana, altrimenti l'AI lo avrebbe rigenerato in un piatto vero, vanificando la
      richiesta. Nuovo test mirato in `piano-validazione.test.ts` (con `regeneratePasto` mockato,
      non AI reale) conferma l'esenzione funziona. **Non verificato**: se l'AI reale adotta
      davvero questa convenzione, e come si comporta la UI con un pasto a ingredienti/nutrizione
      vuoti (non toccata in questa sessione).
    258 test passano (255 + 3 nuovi), lint e build puliti. Dettagli completi, incluse le citazioni
    esatte dei commit e dei file toccati, in `BACKLOG.md` (voci aggiornate, non nuove voci
    separate, per tenere la cronologia di ciascun problema in un unico punto).
30. **(questa sessione, dopo upgrade a Vercel Pro)**: verifica dal vivo (2 chiamate reali a
    `modificaPiano`, Sonnet 5.5) dei fix di Task 1 e Task 3 sopra, con l'API key fornita
    direttamente dal founder in chat e scritta solo in `.env.local` (gitignored, mai committata).
    - **Task 1 confermato risolto**: piano di test con "Petto di pollo" condiviso tra due piatti
      (Lunedì 300g, Mercoledì 400g), richiesta "ho già comprato il petto di pollo" ->
      `modificaApplicata: true`, l'AI ha sostituito ENTRAMBI i piatti, zero "pollo" residuo.
    - **Task 3 parzialmente confermato**: con la frase esatta del bug originale ("Giovedì mangio
      fuori") il rifiuto è sparito e la convenzione pasto-vuoto viene applicata correttamente
      (`ingredienti: []`). Ma con una frase paraphrasata di intento identico ("non devo cucinare
      per la cena di giovedì") l'AI ha smesso di rifiutare ma ha proposto una ricetta vera invece
      del pasto vuoto — il bug principale (rifiuto) è risolto, la convenzione specifica non è
      robusta a ogni fraseggio. Non ancora verificato: comportamento UI con un pasto a
      ingredienti/nutrizione vuoti.
    - Smoke test scritti in file temporanei `src/lib/__*.smoke.test.ts`, eseguiti, output
      catturato, poi cancellati prima di qualunque commit (nessuna traccia nel diff). `BACKLOG.md`
      aggiornato in-place con gli esiti verificati. **Non verificabile da questo sandbox**: se
      Vercel Pro (300s) risolve davvero il timeout di generazione piano — richiede un test
      sull'app deployata vera, non riproducibile qui.
31. **(questa sessione, su richiesta esplicita del founder di un test end-to-end più rigoroso)**:
    riverificati Task 1 e Task 3 con un piano generato REALMENTE da `generateMealPlan` (non più
    una fixture scritta a mano) e, per Task 3, passando anche dalla pipeline di produzione
    completa (`validaGiorni` + `assicuraVarieta`, non solo `modificaPiano` isolato) — chiude i due
    gap lasciati aperti dalla verifica precedente (entry #30).
    - **Task 3**: "Giovedì mangio fuori, togli il pasto" -> accettata, slot vuoto creato. Passato
      lo slot per `assicuraVarieta` (stesso percorso della route reale dopo ogni modifica): lo
      slot vuoto non viene rigenerato come doppione — l'esenzione funziona anche su un piano AI
      reale, non solo nei test mockati.
    - **Task 1 su scala maggiore**: nel piano generato, "olio extravergine d'oliva" compariva in
      5 giorni su 7. Richiesta di rimozione -> zero occorrenze residue in tutti i 5 giorni,
      confermato assente anche dalla lista spesa ricostruita con `buildGroceryList` (non solo nel
      piano stesso).
    - Costo misurato delle 2 chiamate `modificaPiano`: $0.21763. Costo di `generateMealPlan` non
      misurabile dall'esterno (quella funzione non restituisce `usage`, a differenza di
      `modificaPiano`/`adattaBudget` — solo le modifiche via chat vengono loggate per costo in
      questa app) — stimato per ordine di grandezza comparabile (~$0.08–0.12) in base alla
      dimensione simile dell'output (21 pasti).
    - Smoke test di nuovo in file temporaneo cancellato dopo l'uso, nessuna traccia nel diff.
      `BACKLOG.md` aggiornato in-place.
32. **(questa sessione)**: implementato il nuovo design system "Groci" (palette navy + logo
    Fredoka), specificato dal founder con valori esatti (hex, font, formule per letter-spacing e
    icona app). Sostituisce la precedente palette crema/terracotta-scuro.
    - **Palette** (`globals.css`): `--dark` passa da `#7a3b22` (terracotta scuro) a `#192338`
      (navy) — ripaint automatico di tutti i bottoni primari/badge/chip selezionati che già
      usavano `bg-dark`/`text-dark`, nessuna modifica ai singoli componenti necessaria.
      `--accent` (`#c4713e`) e `--ink` (`#1c1b17`) restano invariati (stesso hex di prima). Nuovi
      token `--error` (`#b14b3c`, messaggi di errore) e `--icon-bg` (`#d9e1f1`, solo per la tile
      dell'icona app). `--bg` unificato a `#fbfaf6` (bianco caldo) per pagina E card — prima erano
      due toni distinti (`--bg` crema `#f3e8d9` per la pagina, `--paper` bianco per le card);
      `--paper` resta come alias dello stesso valore per non dover rinominare le classi
      `bg-paper` già usate ovunque. `clay`/`honey`/`tan-soft` invariati (restano la coppia
      semantica di rischio/attenzione alimentare, non fanno parte di questo restyle).
    - **Migrazione semantica error vs rischio**: gli ~9 punti che mostravano un vero messaggio di
      errore testuale (stato `error`/`errore*`, validazione form o errori di rete) sono passati da
      `text-clay` al nuovo `text-error` — `impostazioni-form.tsx`, `menu-view.tsx` (4 punti),
      `grocery-list.tsx`, `checkin-form.tsx` (2 punti), `onboarding/page.tsx`. Lasciati `text-clay`
      invece i 3 punti che sono avvisi di rischio alimentare, non errori: "Non adatto." in
      `menu-view.tsx` (allergeni) e "Scaduti."/"In scadenza domani." in `frigo/page.tsx`
      (scadenze) — stesso principio della coppia semantica già descritta sopra.
    - **Font**: aggiunto Fredoka (peso 500, via `next/font/google`) solo per il wordmark, non per
      testo UI (resta Jost). `components/logo.tsx` riscritto: testo sempre minuscolo `"groci"`
      (mai "Groci"), colore `text-dark` (prima `text-ink`), letter-spacing calcolato
      (`size * -0.097`px), niente più rotazione -3° (era un tocco "scritto a mano" in Caveat
      Brush, non più coerente con un wordmark Fredoka pulito). Verificato visivamente con
      Playwright su `/onboarding` (size 78) — reso correttamente.
    - **Icona app**: nuovo modulo `src/lib/app-icon.tsx` (condiviso) genera via `next/og`
      `ImageResponse` una tile squircle (`border-radius` ~22% della dimensione, sfondo
      `--icon-bg`) col wordmark "groci" centrato (font-size ~43% della tile, letter-spacing
      -9.7% del font-size, `transform: translateY` di circa -11% del font-size per compensare
      otticamente la gambetta discendente della "g" di Fredoka — confermato via satori/`next/og`,
      che supporta `transform`). Font Fredoka-Medium.ttf scaricato da Google Fonts in
      `src/assets/fonts/` (satori non può usare `next/font`, richiede il buffer del file
      direttamente). File creati: `app/icon.tsx` (32×32, favicon), `app/apple-icon.tsx` (180×180),
      `app/icon-192/route.tsx` e `app/icon-512/route.tsx` (Route Handler semplici, URL stabili
      `/icon-192`/`/icon-512` non generate-dal-convention-file, referenziate direttamente in
      `manifest.ts` per l'installazione PWA — il convention file `icon.tsx` con
      `generateImageMetadata` avrebbe prodotto URL con hash, scomode da hardcodare lì).
      Rimossi `src/app/favicon.ico` e `public/logo.png` (branding vecchio, non più referenziati
      da nessuna parte dopo l'aggiornamento di `manifest.ts`) — **nota**: alcuni browser datati
      richiedono `/favicon.ico` direttamente ignorando il `<link rel="icon">`; senza quel file
      danno un 404 innocuo in console, non un errore visibile all'utente. Verificato con
      screenshot reali (`icon-512`, `icon-192`): centratura e proporzioni corrette.
    - 258 test invariati (nessuna logica di business toccata), lint e build puliti.
33. **(questa sessione, dopo che il founder ha segnalato in produzione "Non sono riuscito a
    generare il piano. Riprova.")**: applicato il fix vero per il bug 🔴 CRITICO già diagnosticato
    il 15 ottobre (max_tokens esaurito dal thinking interno su un piano a 21 pasti), mai fatto
    prima per limiti di budget API in quella sessione.
    - **Fix** (`src/lib/claude.ts`): `generateMealPlan`, `modificaPiano`, `adattaBudget` convertite
      da `client.messages.parse()` a `client.messages.stream()` + `.finalMessage()` — stessa forma
      del risultato (`parsed_output`, `usage`), nessun altro codice chiamante toccato.
      `max_tokens` alzato da 20000 a 64000 (nuova costante `MAX_TOKENS_PIANO_COMPLETO`): possibile
      solo in streaming, perché il tetto ~21333 che l'SDK impone alle chiamate non-streaming (vedi
      commento preesistente in BACKLOG) non si applica quando `stream: true`. Confermato via
      lettura del sorgente dell'SDK (`node_modules/@anthropic-ai/sdk/client.js`,
      `calculateNonstreamingTimeout`) che il limite è calcolato come `maxTokens > 128000*10/60`
      (~21333) SOLO quando `!body.stream` — nessun limite equivalente lato SDK per lo streaming.
      `regeneratePasto`/`confrontaScontrino` NON toccate (output piccolo, mai stati a rischio).
    - **Mock test aggiornati** (`claude.test.ts`): il finto `client.messages.stream()` delega a
      `mockParse` (stesso `vi.fn()` già usato per `.parse`), così ogni test esistente continua a
      configurare la risposta con `mockParse.mockResolvedValueOnce(...)` senza sapere quale dei
      due venga chiamato dalla funzione sotto test — zero test riscritti, solo il mock esteso.
    - **Verifica dal vivo**: prima un baseline col codice VECCHIO (3 generazioni reali, tutte
      riuscite, 60-68s ciascuna) poi 3 generazioni reali col codice NUOVO (streaming, tutte
      riuscite, 67-74s ciascuna, 21 pasti completi ogni volta). **Il bug non si è ripresentato né
      prima né dopo il fix in questi campioni** — è intermittente/probabilistico, non riproducibile
      a comando, quindi questa verifica NON dimostra con certezza che il fix risolva l'esatto
      errore segnalato dal founder lo stesso giorno. Resta comunque il fix corretto per il
      meccanismo già diagnosticato (max_tokens condiviso col thinking), e il tetto più alto in
      streaming rende l'esaurimento strutturalmente più difficile. **Se l'errore si ripresenta**,
      considerare altre cause non ancora escluse (errore Supabase, rate limit Anthropic, timeout di
      rete) — i log Vercel della chiamata fallita aiuterebbero a restringere il campo.
    - Smoke test temporanei (`__repro-timeout.smoke.test.ts`, `__verifica-streaming.smoke.test.ts`)
      scritti, eseguiti, cancellati prima del commit — nessuna traccia nel diff.
    - 258 test, lint, build puliti dopo il fix.
    - **Addendum (stessa sessione, dopo il deploy)**: il founder ha rivisto lo stesso errore anche
      dopo il merge del fix — causa reale diversa, un `401 authentication_error` dall'API
      Anthropic (letto dal log Vercel: `generateMealPlan error (equilibrato): Error: 401 ...
      type: "authentication_error"`). La chiave `ANTHROPIC_API_KEY` configurata su Vercel era
      scaduta/sbagliata (probabilmente non aggiornata dopo che il founder ne aveva generata una
      nuova su console.anthropic.com, la stessa data mi in chat per i test di questa sessione — che
      infatti ha funzionato per tutte le chiamate reali fatte qui). **Nessuna modifica al codice
      necessaria**: il fix è stato aggiornare `ANTHROPIC_API_KEY` nelle Environment Variables del
      progetto su Vercel e rifare un deploy. Lezione per diagnosi future: un `401` è sempre e solo
      un problema di credenziali/ambiente, mai un bug applicativo — prima di cercare nel codice,
      chiedere il log Vercel della chiamata fallita.
34. **(questa sessione)**: implementati i campi mancanti del design system Onboarding/Menu (la
    palette/logo/icona erano già stati completati in una sessione precedente, vedi entry #32) —
    tutti i cambi erano richiesti con una spec esatta (titoli, opzioni, stile).
    - **`src/components/form-kit.tsx`**: nuovo componente `Select` condiviso (sfondo `bg`, nessun
      bordo, radius 14px, padding 14px, Jost 15px, chevron SVG a destra assoluto) — accetta sia
      `string[]` sia `{value,label}[]` come opzioni, riusato in tutti i select sotto.
    - **`src/lib/opzioni-profilo.ts`**: nuova `PERSONE_OPTIONS` (value/label "1 persona" … "6 o più
      persone").
    - **`src/components/supermercato-selector.tsx`**: aggiunta prop `variant?: "chips" | "select"`
      (default `"chips"`, comportamento invariato per `impostazioni-form.tsx`/`checkin-form.tsx`,
      che non passano la prop) — `"select"` usata solo dall'Onboarding, stesse opzioni in entrambe
      le rese.
    - **`src/app/onboarding/page.tsx`**:
      - Passo 2 (persone a tavola): da `<input type="number">` a `<Select>` con `PERSONE_OPTIONS`.
      - Passo 3 (obiettivi): `form.obiettivo` cambiato da `string` a `string[]`; titolo "Quali sono
        i tuoi obiettivi?" + sottotitolo "Puoi selezionarne più di uno."; radio → checkbox
        (`toggleInArray`, già esistente). `canAdvance`/validazione invariati (`.length > 0`
        funziona identico su stringa e array). In `handleSubmit`, `form.obiettivo.join(", ")` per
        il backend che si aspetta ancora un'unica stringa (schema DB/`ProfiloPerPiano` non
        toccato, fuori scope).
      - Passo 4 (cucina preferita): da chip multi-toggle a `<Select>` a scelta singola — il valore
        resta `form.cucina: string[]` per compatibilità con `preferenze.cucina?: string[]` a valle
        (`ProfiloPerPiano`), ma lo `<select>` nativo permette una sola scelta (`onChange` imposta
        `[value]`).
      - Passo 7 (supermercato): `<SupermercatoSelector variant="select">`.
    - **`src/lib/claude.ts`**: `obiettivoConNota` — match da `===` a `.includes()` su "Ridurre gli
      sprechi", per restare valido anche quando l'obiettivo arriva come stringa composta da più
      valori uniti (es. "Mangiare meglio, Ridurre gli sprechi") — altrimenti quella nota importante
      (vedi commento nella funzione, evita che l'AI interpreti "ridurre sprechi" come "comprare
      meno ingredienti diversi") smetteva di scattare ogni volta che non era l'UNICO obiettivo
      scelto.
    - **`src/app/piano/[token]/menu/menu-view.tsx`**: riga di testo sotto `<ModalitaToggle>`,
      condizionale su `modalita` (routine/scoperta), testo esatto dalla spec.
    - Verificato visivamente con Playwright tutti e 4 i passi onboarding modificati (screenshot
      reali, non solo lettura codice) — la descrizione Routine/Scoperta nel Menu NON verificata dal
      vivo (richiede un piano reale via Supabase, irraggiungibile da questo sandbox), solo
      revisione del codice.
    - 258 test, lint, build puliti (nessuna logica di business toccata, solo UI/testo/tipo di un
      campo).
35. **(questa sessione, dopo che il founder ha segnalato lentezza e poi il log Vercel esatto)**:
    risolto il timeout 🔴 CRITICO su `/api/piano/generate` già previsto in BACKLOG — confermato dal
    founder con il log reale: `Vercel Runtime Timeout Error: Task timed out after 300 seconds`.
    - **Causa**: con un budget impostato, Equilibrato girava sempre per primo in sequenza (con fino
      a 2 tentativi di `adattaBudget` se sopra budget, ognuno un'intera chiamata AI in streaming su
      21 pasti), e SOLO DOPO partivano Risparmio/Abbondante — in parallelo tra loro, ma non con
      Equilibrato. Tempo totale = `tempo(Equilibrato) + max(Risparmio, Abbondante)`, facile da
      superare 300s con più tentativi budget in gioco.
    - **Fix 1** (`src/app/api/piano/generate/route.ts`): quando il profilo ha un budget
      settimanale, i target di Risparmio (-20%) e Abbondante (+20%) sono ora calcolati da QUEL
      budget invece che dal costo reale di Equilibrato — questo permette di lanciare tutti e 3 gli
      scenari in `Promise.allSettled` insieme fin da subito, circa dimezzando il tempo totale.
      **Cambio di comportamento deliberato e concordato con l'utente**: prima i delta erano sempre
      relativi al costo EFFETTIVO di Equilibrato (anche con budget impostato); ora, quando c'è un
      budget, sono relativi al budget DICHIARATO. Senza budget impostato nessun cambiamento (resta
      sequenziale, serve comunque il costo reale di Equilibrato come riferimento).
    - **Fix 2** (`src/lib/piano-validazione.ts`): `MAX_TENTATIVI_BUDGET` da 2 a 1 — un tentativo
      `adattaBudget` in meno per scenario nel caso peggiore. Non tocca `MAX_RIGENERAZIONI`
      (allergeni) né `MAX_RIGENERAZIONI_VARIETA`, lasciati a 2 — sicurezza invariata. Un test in
      `piano-validazione.test.ts` aggiornato di conseguenza (atteso 1 tentativo, non più 2).
    - **`maxDuration` NON alzato** (resta 300, non portato a 800): valutato ma scartato dopo aver
      verificato via web search che Vercel Pro arriva a 800s SOLO con "Fluid Compute" attivo
      esplicitamente nelle impostazioni del progetto — non verificabile da questo sandbox, e
      dichiarare un valore più alto senza quello rischia di far fallire il build/deploy invece di
      limitarsi a non avere effetto. Se il timeout si ripresenta nonostante questo fix, il prossimo
      passo è verificare Fluid Compute con l'utente.
    - **Verificato dal vivo**: replicata la logica di `generaScenario` (bypassando le parti
      Supabase — dispensa/calibrazione/favorito, non toccate da questo fix) con un budget
      volutamente irrealistico (35€) per forzare `adattaBudget` su tutti e 3 gli scenari (caso
      quasi-peggiore) — **122.9s totali per i 3 scenari insieme**, ben sotto i 300s (contro i 236s
      misurati il 15 ottobre con la struttura sequenziale, in un caso meno estremo).
    - Smoke test temporaneo (`__verifica-parallelizzazione.smoke.test.ts`) scritto, eseguito,
      cancellato prima del commit — nessuna traccia nel diff.
    - 258 test, lint, build puliti.
36. **(questa sessione)**: 3 task sul Menu e sul flusso "mangio fuori", su richiesta del founder con
    screenshot di riferimento per il primo.
    - **Task 1 — selettore giorni orizzontale**: NON era una regressione CSS come pensava il
      founder — cercato in tutto il codice e nella cronologia git, questo pattern (7 giorni in riga,
      scrollabile, giorno selezionato evidenziato) non è mai esistito: il Menu mostrava tutti i 7
      giorni impilati verticalmente, ognuno con tutti i suoi pasti sempre visibili. Costruito da
      zero in `menu-view.tsx`: nuovo stato `giornoSelezionato` (default: oggi se cade nella
      settimana mostrata, altrimenti lunedì — calcolato al VOLO in `giornoCorrente`, non con un
      `useEffect` + `setState`, che l'eslint-plugin di React scoraggia esplicitamente per questo
      pattern — "compute during render" invece di sincronizzare uno stato derivato), riga di pill
      orizzontali (`overflow-x-auto`) con giorno abbreviato + numero del giorno, contenuto
      sottostante filtrato al solo giorno selezionato invece di tutti e 7. La selezione per lo
      scambio pasti (`pastoSelezionato`/`pastoProposto`) resta invariata: è stato verificato che
      funziona ancora perché è uno stato indipendente da quale giorno è visibile — cambiare giorno
      con il selettore non la perde.
    - Nuovi helper in `src/lib/settimana.ts` (con test): `giornoAbbreviato` (es. "Lun", riusa la
      mappa già privata usata da `etichettaGiorno`), `numeroGiorno` (solo il numero del mese),
      `rangeSettimana` (es. "12–18 ottobre", gestisce anche il cambio mese). Rimossa la
      ridondanza nel subtitle di `PageHeader` del Menu, che prima ripeteva "Settimana del
      {data grezza ISO}" sopra il nuovo header "Settimana del 12–18 ottobre" (formattato) appena
      aggiunto — ora dice solo "Ciao {nome}".
    - **Task 2 — azione "mangio fuori" visibile**: nuovo pulsante evidenziato (bordo tratteggiato
      accent, icona forchetta) subito sotto il selettore giorni, per il giorno correntemente
      selezionato — prima l'unico modo era scriverlo in chat, non scopribile. Riusa lo STESSO
      motore (`applicaModifica`, già usato da "Proponi un piatto diverso") con il messaggio
      `"${giorno} mangio fuori, non serve cucinare per nessun pasto di quel giorno."` — nessun
      percorso parallelo, stessa validazione/stesso `modificaPiano` della chat libera.
    - Verificato tutto visivamente con Playwright: creata una pagina di preview temporanea
      (`src/app/preview-menu-tmp/`, mai `__preview-menu` — Next.js tratta le cartelle con prefisso
      `_` come "private folders" escluse dal routing, dà 404) che renderizza `MenuView` con dati
      finti (`creaPianoEsempio()`), senza bisogno di Supabase dato che il componente prende tutto
      via props — cancellata prima del commit. Confermato: selettore orizzontale corretto, scroll
      su viewport stretto, click cambia giorno e contenuto, box "mangio fuori" si aggiorna col
      giorno giusto. **Attenzione cache**: dopo aver cancellato la pagina di preview, `npm run
      build` falliva citando un modulo del `validator.ts` generato da Next.js che puntava ancora
      alla pagina cancellata — `rm -rf .next` prima del rebuild ha risolto (cache stale, non un
      bug reale).
    - **Task 3 — ampliamento scope "mangio fuori" a Frigo/Andamento**: investigato su richiesta
      esplicita (vedi `BACKLOG.md`, voce "Stato dedicato 'pasto fuori/vuoto'") — conclusione:
      nessuna modifica di logica necessaria, il sistema era già corretto per costruzione (Frigo e
      Andamento non leggono mai il piano pasto-per-pasto, dipendono solo da `buildGroceryList`,
      che già ignora correttamente un pasto a `ingredienti: []`). Aggiunti comunque test di
      regressione in `grocery.test.ts` per blindare questo comportamento esplicitamente.
    - 268 test (258 + 10 nuovi: 7 in `settimana.test.ts`, 3 in `grocery.test.ts`), lint e build
      puliti.
37. **(questa sessione)**: 4 bug segnalati dal vivo dal founder, trattati separatamente.
    - **Bug A — Cuore Preferiti intermittente (CORRETTO)**: investigato in `menu-view.tsx`.
      L'aggiornamento ottimistico AVEVA già un rollback in caso di errore esplicito dalla server
      action — non era quello il problema. Trovate 2 cause reali: (1) il rollback era silenzioso,
      nessun messaggio mostrato all'utente, e nessun `try/catch` attorno alla chiamata (un'eccezione
      di rete, non solo un `{ error }` esplicito, passava inosservata); (2) **race condition vera**:
      nessun guard contro tap ripetuti sullo stesso cuore — due tap ravvicinati inviano due
      scritture concorrenti (es. "aggiungi" lento e "rimuovi" veloce) senza alcun ordine garantito,
      lo stato ottimistico finale in UI può non corrispondere a quanto salvato davvero su Supabase.
      **Fix**: nuovo `Set<string>` `preferitiInCorso` (chiavi = nome pasto normalizzato) che blocca
      un secondo tap sullo STESSO cuore finché il primo non ha finito (altri cuori restano
      tappabili); `try/catch` aggiunto; nuovo `erroreFavorito` mostrato in UI invece del rollback
      silenzioso.
    - **Bug B — scambio colazione↔pranzo (NESSUN BUG TROVATO)**: investigato
      `handleTapScambia`/`scambiaPasti` (route)/`conflittiDopoScambio` (`varieta-giorno.ts`) — lo
      scambio è interamente basato sulla POSIZIONE (indice 0/1/2), mai su `pasto.tipo`: nessun
      vincolo di tipo esiste in nessun punto della catena. L'unico codice "type-aware" è
      `suggerisciGiornoAlternativo` (stesso indice/tipo), ma è solo la proposta ALTERNATIVA
      mostrata quando c'è un conflitto di varietà — non blocca lo scambio cross-tipo, che resta
      comunque disponibile via "Scambia comunque". **Verificato empiricamente** (pagina di preview
      temporanea con un piano a 3 pasti/giorno): armato lo scambio su una colazione, cambiato
      giorno col selettore, toccato un pranzo di un altro giorno — il flusso di conferma/conflitto
      è partito normalmente, nessun blocco. Nessuna modifica fatta: il founder probabilmente ha
      interpretato come "bloccato" la necessità di cambiare giorno col nuovo selettore (vedi entry
      #36) per raggiungere un pasto di tipo diverso in un altro giorno — un problema di
      scopribilità eventuale, non un bug di logica.
    - **Bug C — leggibilità periodo di conservazione nel Frigo (CORRETTO)**: il testo
      (`conservazioneTipica` + data scadenza stimata) usava `text-xs text-ink/55` (12px, 55%
      opacità) — più piccolo e con meno contrasto del testo secondario equivalente usato altrove
      nell'app (es. `text-[13px] text-ink/65` per il sottotitolo degli ingredienti nel Menu).
      **Fix**: allineato a `text-[13px] text-ink/65`, stessi token di colore/font già in uso,
      nessun pattern nuovo introdotto. Verificato visivamente con una pagina di preview temporanea.
    - **Bug/domanda D — soglia pallino rosso (SOLO INVESTIGAZIONE, nessuna modifica)**: soglie
      esatte in `scadenza-frigo.ts` — rosso se restano ≤1 giorno, arancione se ≤3 giorni, altrimenti
      verde (valori ASSOLUTI, non relativi al periodo di conservazione del prodotto). Con l'esempio
      del founder (ceci aperti lunedì, controllati martedì): **in nessuna categoria di conservazione
      esistente (fresco 4gg, frigo_aperto 7gg) il codice attuale produce rosso un giorno dopo
      l'acquisto** — il caso più vicino è arancione (categoria "fresco", 3 giorni rimanenti).
      Discrepanza non spiegata dalla sola lettura del codice: possibili cause riportate al founder
      in `BACKLOG.md` (la data usata è il lunedì di generazione della lista spesa, non
      necessariamente il giorno reale di acquisto; possibile lettura visiva arancione/rosso; il
      testo per `frigo_aperto` dice "5-7 giorni" ma il calcolo usa sempre 7, non 5). Decisione sulla
      soglia rimandata al founder.
    - Pagine di preview temporanee (`preview-menu-tmp`, `preview-frigo-tmp`) create e cancellate
      per ogni verifica visiva, nessuna traccia nel diff finale.
    - 268 test invariati (nessun nuovo test automatico per Bug A: è uno stato di UI/race
      condition, non una funzione pura — coerente con la filosofia di test già in uso nel repo,
      che copre solo funzioni pure/helper, non interazioni di componenti), lint e build puliti.
38. **(questa sessione)**: 2 correzioni rapide sul Menu, dopo feedback dal vivo del founder.
    - **Pallini giorni non distribuiti sull'intera riga**: `flex shrink-0` lasciava ogni pill alla
      sua larghezza naturale, lasciando spazio vuoto a destra su schermi più larghi del mobile
      (dentro il `max-w-2xl` del contenuto). Cambiato a `flex-1 min-w-11` — condividono la
      larghezza in parti uguali, `overflow-x-auto` resta come fallback per viewport troppo
      stretti. Verificato a 1200px, 420px, 320px.
    - **Rimosso il box dedicato "[giorno]: mangio fuori" introdotto nell'entry #36 (Task 2)**:
      discussione col founder ha chiarito che applicava "mangio fuori" a TUTTO il giorno
      (colazione+pranzo+cena insieme) senza modo di scegliere un singolo pasto — ambiguità reale
      non risolta a sufficienza da un singolo bottone. Invece di aggiungere scelta granulare (3
      chip per tipo pasto, mia proposta iniziale), il founder ha chiesto di tornare alla chat in
      linguaggio naturale già esistente (che gestisce correttamente qualsiasi granularità, es.
      "salta solo il pranzo di giovedì"), ma SPOSTATA dal fondo della pagina a subito sotto il
      selettore giorni, per risolvere il problema di scopribilità originale senza introdurre
      l'ambiguità del bottone a livello giorno. Rimossi `handleMangioFuori`,
      `giornoMangioFuoriInCorso`, `ForchettaIcon` (tutti introdotti nell'entry #36, ora morti).
    - 268 test, lint, build puliti (nessuna logica toccata, solo riposizionamento JSX + CSS).
39. **(questa sessione, Bug E — "ancora lento" riaperto dal founder dopo conferma nell'uso reale)**:
    profiling vero con una generazione reale (non solo lettura del codice come il 28/10), stesso
    percorso della route di produzione (3 scenari paralleli, profilo celiaco, budget 70€). Dettagli
    numerici completi in `BACKLOG.md`. In sintesi: **confermato che il parallelismo reale funziona**
    (i 3 `generateMealPlan` partono insieme, 65-81s ciascuno) — la causa vera è che **tutti e 3 gli
    scenari hanno superato il budget alla prima generazione**, facendo scattare `adattaBudget` (1
    chiamata AI in più per scenario, 34.5-49.5s) che di fatto raddoppia il tempo di ogni scenario.
    Tempo totale wall-clock: 130.5s. Nessun fix applicato: la causa è una scelta di design (quanto
    irrigidire il prompt sul budget, se saltare la correzione per gli scenari di confronto,
    se cambiare strategia di risposta a progressive loading) — tre opzioni presentate al founder,
    in attesa di decisione.
    - **Nota per profiling futuri**: `adattaBudget` (a differenza di `modificaPiano`/
      `confrontaScontrino`) non restituisce `usage`/costo — il costo di questo profiling (6
      chiamate reali: 3× `generateMealPlan` + 3× `adattaBudget`) è stato stimato (~$0.60) non
      misurato con precisione. Se si ripete un profiling simile, valutare se vale la pena
      aggiungere quel tracking anche lì.
    - Smoke test temporaneo (`__profiling-genera-piano.smoke.test.ts`) scritto, eseguito,
      cancellato prima del commit — nessuna traccia nel diff, nessuna modifica al codice di
      produzione in questo giro.
40. **(questa sessione, Bug E — fix applicato dopo decisione del founder)**: tra le 3 opzioni
    presentate nell'entry #39, il founder ha chiesto la mia raccomandazione e ha approvato prima
    Opzione A, poi (dopo che A è risultata peggiorativa nel test dal vivo) Opzione C.
    - **Opzione A (irrigidire il prompt budget in `buildContestoProfilo`, in `claude.ts`) — PROVATA
      E REVERTITA**: aggiunta un'istruzione "punta comodamente sotto il budget, margine 15-20%"
      (mirror della frase già usata in `adattaBudget`). Testata dal vivo con una generazione reale:
      risultato PEGGIORE, non migliore — overshoot +140.4% contro il +39.7% di base (confronto
      n=1 vs n=1, quindi statisticamente debole, ma comunque un segnale negativo netto che non
      giustificava altre iterazioni a pagamento). Revertita per intero, testo del prompt tornato
      esattamente quello originale.
    - **Opzione C (progressive loading per scenario) — IMPLEMENTATA**: nel percorso con budget
      impostato, invece di generare tutti e 3 gli scenari in un'unica risposta HTTP (fino a 130s
      di attesa prima di vedere qualunque cosa), il client ora fa 3 chiamate parallele indipendenti
      a un nuovo endpoint `/api/piano/generate/scenario` (`{ token, chiave, favorito }`), e ogni
      scenario appare in UI non appena il SUO è pronto.
      - Estratta la pipeline di generazione (`generateMealPlan` → `validaGiorni` →
        `adattaEntroBudget` → eventuale inclusione Preferito) dalla route in una funzione
        condivisa `generaScenario` (nuovo file `src/lib/piano-scenario.ts`, insieme a
        `DELTA_RISPARMIO`/`DELTA_ABBONDANTE`, `ETICHETTA_SCENARIO`, `targetBudgetScenario`), usata
        sia dalla route principale che dalla nuova.
      - `POST /api/piano/generate` (percorso budget impostato): non genera più nulla, risponde
        subito con `{ needsScenari: true, settimana, favorito }` (il `favorito` è scelto UNA sola
        volta qui — la scelta è in parte casuale — e riusato identico nelle 3 chiamate successive,
        stesso invariante di prima).
      - Nuova `POST /api/piano/generate/scenario`: rilegge il profilo da Supabase per token (MAI
        fidata della chiave `restrizioni` dal client — invariante di sicurezza allergeni
        invariato, `validaGiorni` rivalida sempre), ricalcola dispensa/fattore di calibrazione
        (lookup deterministici, ripeterli 3 volte costa pochi ms, non chiamate AI), genera UN SOLO
        scenario con `generaScenario` e lo ritorna.
      - Percorso SENZA budget impostato: invariato, stessa logica sequenziale-poi-parallela di
        prima in un'unica risposta (non coinvolto dal profiling, nessun motivo di toccarlo).
      - `menu-view.tsx`: `handleGenerate` smista su `data.needsScenari` — se vero, inizializza
        `scenari` a `[]` e `scenariInCorso` a tutte e 3 le chiavi, poi lancia le 3 chiamate a una
        nuova `generaScenarioSingolo` SENZA attenderle (fire-and-forget: ognuna aggiorna lo stato
        React in autonomia quando risponde). Il rendering ora itera su un ordine fisso
        `["risparmio","equilibrato","abbondante"]` (non sull'ordine di arrivo, che varierebbe ad
        ogni richiesta) mostrando la card pronta se lo scenario è arrivato, un placeholder con
        spinner se è ancora in `scenariInCorso`, altrimenti nulla. Il badge di variazione % (es.
        "-20%") resta nascosto per Risparmio/Abbondante finché Equilibrato (la base del confronto)
        non è arrivato, invece di calcolarlo su una base inesistente/zero.
      - Verificato: `npm run build`, `npm run lint`, `npx vitest run` (268 test) puliti. Verifica
        visiva con una pagina di preview temporanea (`preview-scenari-progressivi-tmp`, cancellata
        prima del commit) che intercetta `fetch` per simulare le 3 risposte con ritardi diversi e
        fuori ordine (abbondante prima, poi risparmio, poi equilibrato per ultimo) — confermato
        via screenshot Playwright: i 3 placeholder appaiono subito, ogni scenario sostituisce il
        proprio placeholder in POSIZIONE fissa appena pronto (non in ordine di arrivo), il badge %
        resta nascosto finché Equilibrato non arriva e compare corretto (-20%/+20%) a tutti e 3
        pronti. Nessuna generazione reale aggiuntiva a pagamento per questa verifica (solo dati
        finti lato client).
    - **Non ancora verificato dal vivo**: il miglioramento di latenza PERCEPITA reale (il client
      vede scenari comparire uno alla volta invece che aspettare tutti insieme) non è stato
      misurato con una generazione reale a pagamento in questa sessione — il comportamento è
      verificato strutturalmente (le chiamate partono in parallelo, non attendono l'un l'altra) ma
      non con un cronometro sul caso reale. Da confermare al prossimo uso dal vivo del founder.

- Gli smoke test in `claude.smoke.test.ts` con un terzo argomento `30_000` **timeoutano spesso
  esattamente a 30s** in questo sandbox per latenza di rete verso l'API reale, non per un bug —
  osservato ripetutamente su più test diversi (generateMealPlan, modificaPiano), non è una
  regressione di una modifica specifica. Il timeout è hardcoded per test (il flag CLI
  `--testTimeout` NON lo sovrascrive): se lo rivedi fallire a ~30008ms, non è automaticamente un
  allarme, prova a isolarlo e a ripeterlo prima di sospettare una regressione reale.
- Ogni migration elencata sopra in `supabase/migrations/` va verificata con l'utente: se non è
  stata ancora eseguita sul Supabase di produzione, qualunque funzionalità che tocca quella
  tabella fallirà silenziosamente (azione via server action) o romperà la pagina (se letta
  durante il render SSR, come successo con `spesa_stato`).
- Non esiste ancora un controllo statico analogo al glutine per le altre restrizioni (lattosio,
  vegano, ecc.) — si affidano solo al prompt dell'AI, nessuna validazione post-generazione.

41. **(questa sessione, feedback dal vivo del founder dopo il deploy di Bug E)**: 9 segnalazioni in
    un colpo solo, dalla pagina di uso reale. Triage:
    - **Frigo — pallini colore non distinguibili (CORRETTO)**: "verde" usava `bg-accent`, quasi
      identico visivamente a `bg-honey` ("arancione") — nessuno dei due è davvero verde nella
      palette navy/terracotta esistente. Aggiunto `--sage` (verde vero), SOLO per questo pallino.
      Dettagli in PR #75.
    - **Frigo — durata non evidenziata (CORRETTO)**: aggiunto testo esplicito "Scade tra N
      giorni"/"Scade oggi"/"Scade domani"/"Scaduto da N giorni", colorato per rosso/arancione.
    - **Frigo — decremento di 1 giorno al giorno (VERIFICATO, nessun bug)**: simulato con uno
      script su 7 giorni consecutivi (acquisto con scadenza stimata a 5 giorni): la sequenza è
      esattamente 5→4→3→2→1→0→-1, un giorno alla volta, nessun off-by-one. Se il founder rivede il
      comportamento sbagliato dal vivo, non è nella funzione `giorniAllaScadenza` — da
      indagare altrove (dato stale, cache, fuso orario del device) con un caso concreto.
    - **Badge percentuale scenari (SOLO INVESTIGAZIONE, nessuna modifica)**: il founder ha
      segnalato "+53% su €57" con budget dichiarato €50 come implausibile. Il calcolo
      (`percentualeSuBase` in `menu-view.tsx`) è matematicamente corretto ma usa come base il
      costo REALE di Equilibrato (€37.59 in quel caso), non il budget dichiarato (€50) né il
      ±20% nominale (`DELTA_RISPARMIO`/`DELTA_ABBONDANTE` in `piano-scenario.ts`) usato solo per
      calcolare i TARGET di generazione. Quando Equilibrato realizza un costo ben sotto il proprio
      target (qui: €37.59 contro €50), lo scarto percentuale rispetto agli altri scenari si
      allontana molto dal ±20% nominale, pur essendo ciascuno scenario entro il proprio target
      individuale — risultato tecnicamente corretto ma percepito come "impossibile". Decisione
      sulla base di calcolo (Equilibrato reale, vs budget dichiarato, vs target nominale di quello
      scenario) rimandata al founder — vedi `BACKLOG.md`.
    - **4 segnalazioni di lentezza (generazione piano ancora lenta anche con Opzione C, cambio
      valori nutrizionali, chat "mangio fuori", "Non l'ho trovato" in Spesa, click "Scoperta") —
      SOLO INVESTIGAZIONE, nessuna modifica**: causa comune identificata per lettura del codice
      (nessun nuovo profiling reale a pagamento in questo giro). Tutte e 4 le azioni, più lo switch
      a "Scoperta", passano per `/api/piano/generate` o `/api/piano/modifica`, che eseguono 1-3
      chiamate AI REALI IN SEQUENZA: la chiamata principale (`generateMealPlan`/`modificaPiano`,
      quest'ultima rielabora l'INTERA settimana anche per modificare un solo pasto) + eventuale
      `regeneratePasto` (se un pasto viene segnalato per allergeni) + eventuale `adattaBudget` (se
      il piano risultante supera il budget — con un budget stretto come €50 questo scatta quasi
      sempre, vedi entry #39/#40). Il progressive loading (Opzione C, entry #40) migliora SOLO la
      latenza percepita della schermata dei 3 scenari iniziali: non tocca `/api/piano/modifica`
      (nutrizione, mangio fuori, non trovato), che resta un'unica richiesta bloccante con 1-2
      chiamate AI sequenziali e uno spinner generico (già presente, non è un problema di feedback
      mancante — verificato in `menu-view.tsx`: spinner già renderizzato per `modificando`,
      `nutrienteInCorso`, `pastoInCorso`). Nessun fix applicato: le vie percorribili (ridurre
      `modificaPiano` al singolo pasto invece dell'intera settimana, saltare `adattaBudget` più
      spesso, un refactoring verso job in background + polling) sono scelte di design/costo,
      rimandate al founder — vedi `BACKLOG.md`.
    - **"Sprechi evitati" e "Spesa stimata vs reale" — SOLO SPIEGAZIONE, nessuna modifica**: già
      documentato chiaramente sia nel codice (`src/lib/sprechi-evitati.ts`) sia nell'UI stessa
      (`andamento/page.tsx` mostra già la scomposizione sotto il numero). "Spesa stimata vs reale"
      per settimana: stimato = `grocery_list.totale_stimato` salvato quando il piano di quella
      settimana fu generato/modificato l'ultima volta; reale = quanto l'utente ha dichiarato di
      aver speso nel check-in di quella settimana. "Sprechi evitati" = valore stimato del cibo
      ancora nel Frigo (quantità × prezzo medio indicativo per categoria, non il prezzo reale
      stimato dall'AI) + (settimane con check-in "nessuno spreco" × €8 di riferimento forfettario
      a settimana). Entrambi sono stime indicative dichiarate come tali in UI, non misure esatte.
42. **(questa sessione, decisioni del founder dopo l'entry #41 + profiling reale su /api/piano/
    modifica)**: il founder ha scelto di tenere il badge percentuale com'è (nessuna modifica — vedi
    `BACKLOG.md`) e di fare un profiling reale sulla lentezza di `/api/piano/modifica` prima di
    decidere il fix, stesso approccio di Bug E.
    - **Profiling eseguito**: smoke test temporaneo (`__profiling-modifica-piano.smoke.test.ts`,
      cancellato prima del commit) che replica la pipeline esatta della route — genera un piano
      reale (profilo celiaco, budget €50) poi applica "mercoledì mangio fuori, non serve cucinare".
      Risultato: `modificaPiano` 32.9s, `validaGiorni` 0.0s, `adattaEntroBudget` 40.7s (budget
      superato, `adattaBudget` scattato) — **73.6s totali percepiti dall'utente per una singola
      modifica in chat**, stessa causa di Bug E (budget stretto → `adattaBudget` quasi sempre
      necessario) sommata al fatto che `modificaPiano` rielabora l'intera settimana invece del solo
      pasto toccato. Costo: 3 chiamate AI reali, ~$0.30. Numeri completi in `BACKLOG.md`.
    - **Nessun fix applicato in questo giro**: la scelta tra le 3 direzioni possibili (restringere
      `modificaPiano` al pasto toccato, ridurre la frequenza di `adattaBudget`, o un refactoring più
      grande verso job in background) resta da fare con il founder nella prossima sessione.
43. **(questa sessione, subito dopo l'entry #42)**: il founder ha scelto la direzione (a) —
    restringere `modificaPiano` ai soli pasti toccati. Implementato e verificato dal vivo.
    - **`src/lib/claude.ts`**: `ModificaOutputSchema` non chiede più l'intero piano (`giorni: 7
      giorni completi`, come prima) ma `pasti_modificati: {giorno, pasto}[]` — un elemento per
      ciascun pasto EFFETTIVAMENTE cambiato, non tutti e 21. `modificaPiano` ricompone il piano
      completo internamente (merge sui `giorniAttuali` ricevuti in input: sostituisce solo le
      coppie giorno+tipo presenti in `pasti_modificati`, il resto resta esattamente quello passato
      in input, mai ripassato dall'AI). Il contratto PUBBLICO di `modificaPiano` non cambia
      (restituisce ancora `giorni: Giorno[]` completo di 7 giorni) — zero modifiche necessarie in
      `/api/piano/modifica/route.ts` o in qualunque altro chiamante. Prompt aggiornato di
      conseguenza (sia nel system sia nel messaggio finale) per chiedere esplicitamente solo i
      pasti cambiati.
    - **Verificato dal vivo con lo STESSO scenario del profiling precedente** (stesso messaggio
      "mercoledì mangio fuori", stesso profilo, stesso budget €50): `modificaPiano` **32.9s → 5.5s
      (~6x più veloce)** — conferma che il costo era quasi tutto output token sprecati a
      ridescrivere pasti rimasti identici. **Tempo totale percepito: 73.6s → 48.8s (-34%)**.
      Verificata anche la correttezza: gli altri 6 giorni risultano byte-per-byte identici al piano
      di partenza, Mercoledì riflette correttamente "fuori casa" su colazione/pranzo/cena. Costo di
      questa verifica: altre 3 chiamate AI reali, ~$0.30 (totale sessione per Bug E + questo fix:
      ~$1.20 circa, su più round di profiling approvati singolarmente dal founder).
    - **Margine NON affrontato in questo giro**: i restanti ~43s sono quasi tutti `adattaBudget`
      (budget ancora superato nel test, €55.15 contro €50) — stessa dinamica di Bug E, causa (b)
      del triage, non scelta oggi. Resta in `BACKLOG.md` se la lentezza residua resta un problema.
    - **Test aggiornati**: `src/lib/claude.test.ts`, tutti i mock della describe
      "modificaPiano — risposta AI simulata" (12 test) convertiti dal vecchio formato
      (`giorni: creaPianoEsempio()`) al nuovo (`pasti_modificati: [...]`) — incluse le due prove
      sul ricalcolo della lista della spesa (ingrediente condiviso tra un pasto toccato e uno no),
      ora più naturali: prima dovevano simulare "a mano" che l'AI riecheggiasse il pasto invariato,
      ora basta ometterlo da `pasti_modificati` e il merge lo preserva da sé. 268 test (stesso
      conteggio di prima, solo mock riscritti), build e lint puliti.
44. **(5 novembre 2026, nuovo giro di segnalazioni dal vivo)**: 5 punti, solo investigazione/
    spiegazione — nessuna modifica al codice in questa entry.
    - **Bug D (aggiornato) — "pallini rossi ovunque", audit quantitativo**: simulato con le
      funzioni reali (`giorniAllaScadenza`/`coloreUrgenza`) la % di vita di un prodotto trascorsa
      in ciascun colore, per durate totali di 2/4/5/7/14/21/30 giorni. Confermata l'asimmetria
      sospettata dal founder: soglie assolute (1gg rosso, 3gg arancione) consumano l'80% della vita
      di un prodotto da 4 giorni (categoria `fresco`, LA PIÙ COMUNE nel Frigo) in arancione/rosso,
      contro il 13-18% di un prodotto da 14-30 giorni. Le uniche 2 categorie con una scadenza
      stimata oggi (`fresco` 4gg, `frigo_aperto` 7gg) sono ENTRAMBE a vita breve — ogni voce
      colorata nel Frigo appartiene per costruzione a una fascia dove arancione/rosso sono la
      norma, non l'eccezione. Tabella completa in `BACKLOG.md`. Decisione sulla soglia rimandata.
    - **Bug E (continuazione) — target nutrizionali alti ~3x più lenti, rischio timeout reale**:
      profiling mirato (stesso profilo/budget €50, ma con `obiettivi_nutrizionali` alti impostati
      per la prima volta in questi test). `generateMealPlan`: 223.9s (contro 65-81s senza target
      nutrizionali) — **~3x più lento**. Con `adattaEntroBudget` (63.1s), **totale 287.0s, a 13s dal
      timeout Vercel di 300s**. Causa probabile: più "pensiero" richiesto per soddisfare vincoli
      numerici precisi insieme a tutti gli altri — diverso dal collo di bottiglia di ieri (quello
      era output sprecato, risolto restringendo `modificaPiano`). Nessun fix applicato: causa
      diversa da ieri, serve una decisione del founder prima di agire (come esplicitamente
      richiesto). Costo: ~$0.15-0.20, 1 generazione.
    - **Domanda — formule di Andamento**: risposta diretta in chat (già tutto documentato in
      codice/UI, nessuna nuova investigazione necessaria): "Risparmiato vs budget" = somma di
      (`budget_stimato` del piano di quella settimana − `spesa_reale` dichiarata nel check-in di
      quella settimana), per ogni settimana con entrambi i valori. "% settimane senza sprechi" =
      check-in con `spreco: false` ÷ check-in con una risposta sì/no data. "€ sprechi evitati" =
      (valore stimato del cibo ancora nel Frigo, quantità × prezzo medio indicativo per categoria —
      vedi `sprechi-evitati.ts`) + (settimane con check-in "nessuno spreco" × €8 di riferimento
      forfettario a settimana). Nessun calcolo nuovo rispetto a quanto già scritto nei commenti del
      codice e mostrato nell'UI stessa sotto ogni numero.
    - **Bug F — "non salva i piatti", nessuna modifica, serve conferma**: confermato che esiste UN
      SOLO meccanismo di salvataggio in tutta l'app (il cuore nel Menu) — quindi è necessariamente
      lo stesso codice di Bug A, già corretto (guard + errore visibile). Ipotesi principale per un
      fallimento residuo: la migration colazione del 15 ottobre (`2026-10-15_add_
      colazione_tipo_preferiti.sql`), mai confermata eseguita su Supabase produzione — se manca,
      salvare un pasto di COLAZIONE specificamente fallisce (vincolo CHECK ancora solo pranzo/cena).
      Non verificabile da questo sandbox (nessun accesso a Supabase produzione). Chiesto al founder
      se il piatto fallito era una colazione e se è comparso un errore visibile.
    - **Bug G — ripetizione ricette**: NESSUNA regressione nel controllo intra-settimana (0
      doppioni nel campione generato per Bug E, logica invariata dal 14 ottobre) — limite onesto
      però: il confronto è per nome ESATTO, non cattura varianti cosmetiche dello stesso piatto.
      CONFERMATO che non esiste (mai esistita) una memoria anti-ripetizione TRA generazioni/
      settimane diverse — `ultima_proposta` in `preferiti-scoperta.ts` serve solo a ruotare il
      Preferito "favorito" di Scoperta, non gli altri 20 pasti. Founder ha scelto di non generare
      una seconda settimana per un esempio concreto (costo non necessario, la risposta dal codice
      è già definitiva).
45. **(5 novembre 2026, decisioni del founder sui 4 punti dell'entry #44 + nuova feature)**:
    - **Soglie colore Frigo**: lasciate come sono — nessuna modifica.
    - **Timeout nutrizione (Bug E)**: rischio accettato per ora — nessuna modifica, resta
      documentato in `BACKLOG.md` se si ripresenta.
    - **Bug F ("non salva i piatti")**: confermato dal founder — il piatto fallito era una
      colazione E compariva il messaggio di errore rosso. Causa confermata: la migration
      `2026-10-15_add_colazione_tipo_preferiti.sql` non è mai stata eseguita sul Supabase di
      produzione. **Azione per il founder, non per me** (nessun accesso al Supabase di
      produzione da questo sandbox): eseguire quel file SQL nel SQL Editor di Supabase. Nessun
      cambio di codice necessario.
    - **Memoria anti-ripetizione tra settimane (Bug G, parte 2) — COSTRUITA**: il founder ha
      chiesto di implementarla dopo che gli ho spiegato cosa significherebbe. Nuovo
      `src/lib/varieta-storico.ts`: `nomiPastiRecenti(supabase, profileId, numSettimane=3)`
      legge i nomi distinti dei piatti dalle ultime 3 settimane salvate (`weekly_plans`),
      esclusi i pasti "mangio fuori". `generateMealPlan` (`claude.ts`) accetta un nuovo
      parametro `nomiRecentiDaEvitare: string[]` e, **SOLO in modalità Scoperta**, aggiunge
      un'istruzione al prompt per evitarli — stesso principio di `assicuraVarieta` (doppioni
      nella stessa settimana), esteso nel tempo. Gate dentro `generateMealPlan` stessa (non solo
      nel chiamante): anche se qualcuno passasse la lista per errore in modalità Routine (il cui
      scopo è l'OPPOSTO: ripetere apposta gli stessi piatti), viene ignorata. Threaded attraverso
      `generaScenario` (`piano-scenario.ts`) e le due route di generazione, ricalcolato
      indipendentemente in ciascuna (stesso pattern già usato per dispensa/fattore di
      calibrazione — deterministico, economico, non serve farlo viaggiare dal client).
      **Deliberatamente solo un'istruzione nel prompt, NESSUN controllo deterministico con
      rigenerazione dopo**: un controllo post-generazione come `assicuraVarieta` avrebbe
      richiesto chiamate AI aggiuntive, in tensione diretta con il lavoro di oggi sulla lentezza
      (Bug E) — un trade-off esplicito, non un oversight. **Non verificato con una generazione
      reale**: il founder ha scelto di consegnare senza spendere altro credito AI in questa
      sessione, fidandosi dei test automatici (il meccanismo del prompt è identico a quello già
      in produzione altrove, es. `istruzioneDispensa`/`nomiDaEvitare` in `regeneratePasto`). Se
      la ripetizione tra settimane continua a presentarsi dopo questo fix, utile un profiling
      reale dal vivo la prossima volta (genera 2 settimane consecutive e confronta). Nuovi test:
      `varieta-storico.test.ts` (4 test, Supabase finto) + 3 test in `claude.test.ts` per il gate
      Scoperta/Routine. 275 test totali (268 + 7 nuovi), build e lint puliti.
46. **(6 novembre 2026, 2 bug segnalati dal vivo dopo PR #77)**:
    - **"Supera il budget" mancante su Risparmio/Abbondante (CORRETTO)**: screenshot del founder
      (budget €50) mostrava tutti e 3 gli scenari sopra i €50 ma l'avviso solo su Equilibrato.
      Causa: controllo hardcoded `chiave === "equilibrato"` in `menu-view.tsx`, che ignorava
      `budget_target`/`budget_superato` già calcolati correttamente dal backend PER OGNI scenario
      (80%/100%/120% del budget). Fix: usa quei campi per tutti e 3, testo diverso per Equilibrato
      ("budget... fissato in Profilo") vs gli altri ("target di questo scenario"). Confermato col
      founder che Abbondante non deve avvisare se resta sotto il SUO target (+20%), anche se sopra
      il budget secco — comportamento voluto, non un secondo bug. Verificato visivamente con una
      preview temporanea che replica esattamente i numeri dello screenshot (cancellata prima del
      commit) — screenshot Playwright conferma i 3 testi corretti.
    - **"Passata di pomodoro" classificata "fresco" invece di "dispensa" (CORRETTO)**: in
      `conservazione.ts`, la keyword generica `"pomodor"` (categoria fresco) veniva controllata
      PRIMA della categoria dispensa, che elenca esplicitamente `"passata"`/`"pomodori pelati"`/
      `"polpa di pomodoro"` — ma questi nomi CONTENGONO "pomodor", quindi `.find()` si fermava
      sempre al match fresco, rendendo quelle 3 voci dispensa irraggiungibili. Fix: dispensa ora
      controllata per prima (le sue keyword sono specifiche, non sottostringhe generiche — un
      pomodoro fresco vero resta su "fresco"). Effetto collaterale positivo: questi 3 ingredienti
      ora finiscono anche in "può aspettare" invece di "da comprare subito" nella Spesa (stessa
      funzione riusata). Nuovi test di regressione in `conservazione.test.ts`.
    - Dettagli completi, numeri esatti e rationale in `BACKLOG.md`. 276 test totali, build e lint
      puliti. Nessuna chiamata AI necessaria per questi due fix (bug di logica/UI deterministica,
      non di generazione).
47. **(6 novembre 2026, verifica sistematica richiesta esplicitamente dal founder: "corretto
    funzionamento adottato ad oggi", senza chiamate AI, dati sintetici dove servivano)**:
    - **Scoperto e quantificato (nessun fix)**: l'ordine prezzi tra i 3 scenari (Risparmio ≤
      Equilibrato ≤ Abbondante) NON è garantito da nessuna parte del codice — simulazione su 4096
      combinazioni di overshoot indipendente mostra che il **57.4%** produce un ordine finale
      invertito. Spiega lo screenshot del founder (Equilibrato €103 più caro di Abbondante €76).
      Causa: 3 generazioni AI indipendenti, nessun controllo incrociato sui risultati finali.
      Scelta di design, non un bug isolato — rimandata al founder.
    - **Trovata e corretta una regressione nel mio stesso fix di ieri**: riordinare "dispensa"
      prima di "fresco" in `conservazione.ts` (per il bug pomodoro) aveva rotto "Fagiolini"
      (ora finiva su dispensa invece di surgelato, stessa famiglia di bug al contrario — "fagioli"
      è sottostringa di "fagiolini"). Il test automatico esistente l'ha intercettata PRIMA del
      commit. Fix definitivo: `categoriaConservazione` non dipende più dall'ordine dell'array per
      le categorie base — vince la keyword più LUNGA tra quelle che matchano (più specifica, quasi
      sempre più corretta), con l'ordine come tie-break solo a parità di lunghezza. Il livello
      "stato" (surgelato/cotto) resta a priorità fissa come prima — applicare lo stesso meccanismo
      anche lì aveva rotto un test esistente ("Filetti di merluzzo surgelati al naturale" deve
      restare surgelato), corretto prima del commit. Audit sistematico di tutte le coppie di
      keyword tra categorie: solo queste 2 collisioni esistono (pomodoro, fagiolini), nessun'altra.
    - **`modificaPiano` (merge `pasti_modificati`)**: verificato robusto con 3 nuovi test sintetici
      nei casi limite (tocca esattamente 1 pasto su 14 lasciando gli altri byte-identici, due
      modifiche per lo stesso slot non crashano, `pasti_modificati` vuoto con `modifica_applicata:
      true` non crasha) — nessun bug trovato, solo copertura aggiunta.
    - **`scadenza-frigo.ts`/`varieta-storico.ts`**: riletti, già ben coperti, nessun problema.
    - 281 test totali (278 + 3 nuovi su `modificaPiano`), build e lint puliti. Nessuna chiamata AI
      in tutta questa verifica — scenari costruiti a mano o con le funzioni reali su dati finti.
48. **(12 novembre 2026)**: chiusi i 2 punti aperti dall'entry #47.
    - **Migration Supabase colazione Preferiti**: non posso eseguirla (nessuna credenziale
      Supabase in questo sandbox, nessun CLI installato — verificato esplicitamente). Ridate al
      founder le istruzioni passo-passo (SQL Editor, SQL esatto da incollare).
      **Confermata eseguita dal founder (1 dicembre 2026)** — vedi `BACKLOG.md`. Chiuso.
    - **Ordine prezzi scenari — FIX APPLICATO** (il founder ha scelto l'opzione "mostra subito,
      riordina quando arrivano tutti e 3", preservando il progressive loading di Bug E): nuova
      `riordinaScenariPerCosto` in `menu-view.tsx`. Una volta che tutti e 3 gli scenari sono
      arrivati (in qualunque percorso), rietichetta chiave/etichetta/target/avviso budget in base
      al costo REALE ordinato — il più economico diventa "Risparmio", il mediano "Equilibrato", il
      più caro "Abbondante", indipendentemente da quale target è stato usato per generarli. Nel
      percorso progressivo (budget impostato), ogni card appare comunque appena pronta con
      l'etichetta provvisoria; il riordino scatta SOLO quando arriva la terza — le card possono
      spostarsi/rietichettarsi in quel momento, comportamento esplicitamente accettato. Con meno
      di 3 scenari (uno fallito) non riordina. Senza budget dichiarato, il riferimento per i target
      ±20% diventa il costo reale di chi finisce al centro. Verificato: 4 nuovi test in
      `menu-view.test.ts` (incluso il caso reale esatto dello screenshot segnalato) + verifica
      visiva con una preview temporanea che replica il percorso progressivo con arrivo fuori
      ordine — screenshot Playwright confermano l'ordine corretto solo dopo il terzo arrivo,
      pagina cancellata prima del commit. 285 test totali, build e lint puliti.

49. **(1 dicembre 2026) — Rimossa completamente la modalità "Scoperta"**, su richiesta esplicita
    del founder dopo aver visto che la generazione dei 3 scenari richiedeva ~3 minuti e aver
    giudicato la modalità stessa non necessaria ("secondo me no" alla domanda se tenerla).
    - **Rimosso**: `ModalitaToggle` (componente + file), il bottone "Altri suggerimenti", lo
      switch Routine/Scoperta e tutta la UI/testo condizionale in `menu-view.tsx`; l'azione server
      `setModalita` (`actions.ts`); la rotazione dei "Preferiti" in Scoperta (file
      `preferiti-scoperta.ts` ELIMINATO — NON lo stesso meccanismo del cuoricino "salva piatto",
      quello resta intatto in `preferiti-actions.ts`); la memoria anti-ripetizione tra settimane
      costruita la sessione precedente (file `varieta-storico.ts` ELIMINATO, era Scoperta-esclusiva
      per design); `ISTRUZIONE_SCOPERTA` e `istruzioneStoricoRecente` nel prompt AI
      (`claude.ts`); i parametri `modalita`/`favorito`/`nomiRecentiDaEvitare` da
      `generateMealPlan` e `generaScenario`.
    - **Comportamento risultante**: l'app ora ha un solo comportamento (quello che prima era
      "Routine"): la generazione riusa sempre l'ultimo piano salvato quando ce n'è uno (nessuna
      chiamata AI), a prescindere dal budget impostato — prima questo riuso scattava solo se
      `profile.modalita === "routine"`, ora è incondizionato. La primissima generazione per un
      profilo nuovo genera comunque i 3 scenari (Risparmio/Equilibrato/Abbondante) come sempre.
      Nessuna differenza di comportamento per chi era già in Routine.
    - **Database**: NESSUNA migration eseguita (nessuna credenziale Supabase in questo sandbox,
      come già verificato in precedenza). La colonna `profiles.modalita` (default `'routine'`,
      check `in ('routine','scoperta')`) e `weekly_plans.modalita_usata` restano nello schema
      live, semplicemente non più lette dall'app — l'app scrive sempre `modalita_usata: "routine"`
      e non legge più né scrive `profiles.modalita`. Profili che avevano `modalita = 'scoperta'`
      da prima si comportano ora come Routine, senza bisogno di alcuna migration. Pulizia di
      `supabase/schema.sql` (rimuovere il valore `'scoperta'` dai check constraint) rimandata: non
      applicabile senza accesso al DB live, e comunque innocua lasciata com'è.
    - Aggiornati anche i test: rimossi `preferiti-scoperta.test.ts` e `varieta-storico.test.ts`
      (file delle feature eliminate), 5 test di `claude.test.ts` sul gate modalità/storico
      recente nel prompt, firme di chiamata aggiornate in `claude.test.ts`/`claude.smoke.test.ts`.
    - Verificato: `tsc --noEmit` pulito, `eslint` pulito (0 warning), 268 test passati (da 285 —
      calo coerente con le feature/test eliminati, nessun test rimasto rotto), build di produzione
      completata senza errori.

51. **(2 dicembre 2026) — Ottimizzazione di `adattaBudget` (entry 50) REVERTITA, confermata dal vivo come una regressione di qualità**: il founder ha mergiato la PR #82 e generato un piano reale in produzione subito dopo. Risultato osservato: generazione più veloce come previsto, ma **il risultato era "sballato"** — i 3 scenari sono finiti tutti molto sopra il proprio target (Risparmio: target €40 → €64.08, +60%; Equilibrato: target/budget €50 → €80.69, +61%; Abbondante: target €60 → €80.78, +35%) e, cosa più sospetta, Equilibrato e Abbondante sono finiti quasi allo STESSO costo (€80.69 vs €80.78) nonostante target diversi — segno che `adattaBudget` non stava più riducendo il costo in modo efficace per nessuno dei tre.
    - **Causa più probabile (non verificata con un secondo giro dal vivo, solo ragionamento su cosa è cambiato)**: la correzione budget funziona per "RIDURRE IL NUMERO DI INGREDIENTI DI BASE DIVERSI... riusando le stesse basi in RICETTE DIVERSE" — un'ottimizzazione intrinsecamente GLOBALE su tutta la settimana, diversa da una modifica locale come "mercoledì mangio fuori" (1-2 pasti, dove la stessa tecnica di `modificaPiano` aveva dato un 6x senza perdita di qualità). Chiedere all'AI di restituire SOLO i pasti cambiati sembra aver reso il modello più conservativo/meno incisivo nel riprogettare la settimana per abbassare il costo, rispetto a quando aveva piena libertà di riscrivere tutto da zero (comportamento precedente). Stesso tipo di esito negativo già osservato il 4 novembre per un tentativo diverso (rafforzare il prompt budget sulla generazione principale: "peggiorava l'overshoot invece di ridurlo") — un secondo segnale che gli interventi di questo tipo su `adattaBudget` tendono a peggiorare la precisione del budget invece di migliorarla, anche quando il ragionamento a tavolino sembrava solido.
    - **Fix: revert completo** di `adattaBudget` alla versione precedente (output = intero piano a 7 giorni, non più `pasti_modificati`) — commit di revert in questa stessa sessione. Verificato: `tsc`/build/eslint puliti, 268 test passati (identico a prima dell'ottimizzazione, visto che i test mockano `adattaBudget` sul suo valore di ritorno).
    - **Lezione per il futuro**: il pattern "restituisci solo i pasti cambiati" NON si generalizza automaticamente da un compito di modifica locale (`modificaPiano`) a un compito di ottimizzazione globale su tutta la settimana (`adattaBudget`) — va verificato dal vivo PRIMA di essere considerato un miglioramento, non solo testato con mock/unit test (che non possono rilevare un peggioramento nella qualità delle scelte dell'AI, solo bug strutturali). La lentezza di `adattaBudget` resta quindi un problema aperto, senza un fix semplice disponibile al momento — le uniche strade restano (b) un prompt più efficace (già tentato una volta con esito negativo, ora due) o (c) un refactoring verso generazione asincrona.

52. **(6 dicembre 2026) — Catalogo di ricette statico + selezione deterministica: schema e algoritmo (nessuna chiamata AI, non ancora collegato a nessuna route)**: il founder ha chiesto come eliminare le chiamate Claude dalla generazione settimanale. Scartata l'idea di scrapare siti di ricette (es. Giallo Zafferano — rischio legale di contenuto editoriale altrui, e comunque ogni ricetta andrebbe ripassata dalla stessa validazione allergeni già esistente). Concordata con lui la strada opposta: un catalogo di ricette generato con Claude UNA TANTUM (offline, non ad ogni piano), poi SELEZIONATO deterministicamente a runtime — zero chiamate AI per la generazione normale, stesso principio già usato per la lista della spesa.
    - **`src/lib/restrizioni-dieta.ts`** (nuovo): estende il controllo deterministico per parola chiave di `allergeni-check.ts` alle 3 restrizioni che oggi si affidano solo al prompt AI (Lattosio, Vegetariano, Vegano) — liste curate a mano, stesso principio, stesse cautele/limiti onesti già documentati per gli allergeni.
    - **`src/lib/catalogo-ricette.ts`** (nuovo): `RicettaCatalogo = Pasto & {id, cucina}` (stessa forma esatta di un pasto generato dall'AI, zero conversione necessaria). **Un solo catalogo, non uno per intolleranza** (il founder aveva proposto un DB per intolleranza — scartato: 8 restrizioni = fino a 2^8 combinazioni, impossibile da mantenere). `restrizioniIncompatibili(ingredienti)` calcola, SEMPRE dagli ingredienti reali (mai da un tag salvato — stessa filosofia di validaGiorni), quali valori di `RESTRIZIONI_OPTIONS` rendono una ricetta incompatibile, unendo i 4 allergeni (incluso "da verificare": qui non c'è un utente che legge l'etichetta, quindi via prudenziale) + le 3 diete sopra.
    - **`src/lib/selezione-piano.ts`** (nuovo): `selezionaScenario(catalogo, profilo, opzioni)` — alternativa deterministica a `generaScenario`. Filtra il catalogo per restrizioni/tempo di cucina/piatti recenti da evitare, poi per ciascun tipo di pasto seleziona 7 ricette distinte con un algoritmo greedy che punta al budget target ricalcolando il residuo ad ogni scelta (converge senza un vero risolutore combinatorio). Supporta: preferenza di cucina (soft, solo se lascia abbastanza scelta), un favorito iniettato dal chiamante, fallback a ripetizione se il catalogo (pilota, piccolo) non ha 7 ricette distinte per un tipo. Riusa `buildGroceryList`/`calcolaNutrizionePasto` invariati — stesso output shape (`RisultatoScenario`-compatibile) di `generaScenario`, pensato per diventarne un sostituto drop-in dopo la validazione col catalogo pilota.
    - **Scelta deliberata, da rivedere se si integra in produzione**: NON passa dalla validazione esistente (`validaGiorni`/`assicuraVarieta`) perché quel percorso, se trova un problema, lo risolve con una chiamata AI (`regeneratePasto`) — la dipendenza che questo lavoro esiste per eliminare. La sicurezza viene dal filtro a monte (ricalcolato ad ogni chiamata) e la varietà per costruzione. Se in futuro serve comunque un controllo finale indipendente, va progettato un fallback deterministico equivalente, non riusato quello esistente as-is.
    - **Non ancora fatto, deliberatamente rimandato**: nessuna chiamata AI per generare le ricette pilota (30-50, concordate col founder come prossimo passo prima di eventuale catalogo completo — costo da stimare e approvare separatamente); nessun collegamento alle route esistenti (`/api/piano/generate*`); nessun matching sugli obiettivi nutrizionali per pasto; l'iniezione dei Preferiti salvati (cuoricino) resta a carico del chiamante (nessuna rotazione automatica ancora cablata, a differenza del vecchio meccanismo Scoperta — reintrodotta solo se richiesta).
    - Verificato: 25 nuovi test (tutti su dati sintetici fatti a mano, nessuna chiamata AI) + i 268 esistenti = 293 totali, `tsc`/build/eslint puliti.

53. **(6 dicembre 2026) — Catalogo pilota generato (42 ricette) + validazione con `selezionaScenario`: trovato un limite strutturale sul budget, non ancora risolto**: seguito dell'entry 52, come concordato col founder. Il founder ha chiesto di procedere con la generazione.
    - **`src/lib/catalogo-pilota.ts`** (nuovo): `CATALOGO_PILOTA`, 42 `RicettaCatalogo` (14 colazione/pranzo/cena), scritte direttamente in questa sessione — stesso principio concordato ("generato con Claude una tantum, offline"), ma senza uno script che chiama l'API Anthropic dal repo: le ricette sono testo strutturato scritto a mano da Claude, validato dal type-checker invece che da una chiamata a runtime. Copertura deliberata: per ogni tipo pasto, 8 ricette vegane (di cui alcune con glutine per testare quel filtro) + 6 non vegane (una per ciascuno di: solo lattosio, uova, carne, pesce, frutta a guscio, più una combo), così ogni valore di `RESTRIZIONI_OPTIONS` lascia un pool ≥7 ricette distinte per tipo pasto (minimo per una settimana senza ripetizioni — pranzo "senza glutine" è al limite esatto, 7). `cucina` sempre una delle `CUCINA_OPTIONS` (mai `null`), per esercitare anche il filtro soft di preferenza cucina. Prezzi per ingrediente stimati a mano (fascia media supermercati italiani, stesso criterio richiesto all'AI in `claude.ts`), porzioni per 1 persona (nessuna riscalatura per famiglie più grandi, limite onesto già annotato nel file).
    - **`src/lib/catalogo-pilota.test.ts`** (nuovo): valida `selezionaScenario` col catalogo vero (non più fixture sintetiche) — piano completo senza restrizioni (21 ricette distinte), un piano per ciascuna delle 7 restrizioni singole, rispetto del tempo massimo di preparazione.
    - **Finding della validazione (il motivo per cui questo passo andava fatto prima di parlare di produzione)**: l'algoritmo greedy in `selezionaPastiPerTipo` punta al target budget sul **costoBase** (somma grezza di `prezzo_stimato_eur`) — ci converge bene (~58€ su un target di 60€ in questa run). Ma il totale che l'utente vedrebbe davvero, `groceryList.totale_stimato` (calcolato da `buildGroceryList`, stesso identico codice del percorso AI, con l'arrotondamento alla confezione reale), è risultato **~5 volte più alto (~307€)**. Causa: ogni ricetta del catalogo introduce il proprio ingrediente da dispensa "speciale" usato una sola volta nella settimana selezionata (es. pinoli, semi di sesamo, sciroppo d'acero, hummus, curry in polvere) — `grocery.ts` non ha una taglia di confezione specifica per questi (la tabella `CONFEZIONI` ne elenca ~25, pensati per alimenti da dispensa "normali": legumi, farina, passata), quindi ricadono sul default generico per reparto Dispensa (500g/500ml), che sovrastima enormemente un vasetto di spezie o condimento. Non è un errore nei prezzi per-ricetta (sono realistici per la quantità di QUELLA ricetta): è che un catalogo con ricette scelte una a una, senza alcuna nozione di "pantry condivisa" per l'intera settimana, non applica il principio che il percorso AI segue esplicitamente (`NOTA_COSTO_CONFEZIONI` in `claude.ts`: riusare gli stessi ingredienti di base in ricette diverse). Riprodotto con un PRNG seedato (stesso risultato su 5 seed diversi): non è un fluke di una singola selezione casuale, è strutturale al catalogo + algoritmo attuali.
    - **NON risolto in questo commit, deliberatamente**: non ho alterato i prezzi delle ricette per far "passare" un numero (avrebbe falsificato dati altrimenti realistici), né toccato `grocery.ts` (codice condiviso col percorso AI in produzione — una modifica lì va discussa e testata a parte, non decisa di riflesso mentre si valida un catalogo ancora scollegato da qualsiasi route). Il test `catalogo-pilota.test.ts` documenta lo scarto esplicitamente invece di nasconderlo con una soglia larga.
    - **Da decidere col founder prima di qualsiasi ulteriore lavoro sul catalogo (completo o collegato a una route)**: tre strade, non a vicenda esclusive — (a) ampliare `CONFEZIONI` in `grocery.ts` con taglie realistiche per spezie/condimenti comuni (beneficerebbe anche il percorso AI, ogni volta che genera un ingrediente di nicchia); (b) curare il catalogo per riusare un pantry più ristretto tra ricette diverse (stesso principio già richiesto all'AI); (c) far puntare `selezionaPastiPerTipo` al totale calibrato (con un ciclo di correzione) invece che al costoBase grezzo. Finché non si decide, **il budget restituito da `selezionaScenario` non è attendibile** — motivo in più, oltre a quelli già in entry 52, per NON collegarlo a nessuna route prima di questa discussione.
    - Verificato: 12 nuovi test + i 293 esistenti = 305 totali, `next build` (che include il type-check reale, a differenza di un `tsc --noEmit` isolato — vedi nota sotto) ed eslint puliti.
    - Nota tecnica: `tsc --noEmit` da solo fallisce su `src/app/layout.tsx` ("Cannot find name 'LayoutProps'") — preesistente, non causato da questo commit (nessun file toccato lì): è un tipo generato da Next.js che `next build`/`next dev` scrivono ma un `tsc` isolato non rigenera. Usare `next build` per il type-check reale di questo progetto, non `tsc --noEmit` a freddo.

54. **(6 dicembre 2026) — Algoritmo di selezione: punta al costo marginale reale invece che al costoBase grezzo (strada "c" dell'entry 53, scelta col founder)**: delle tre strade proposte nell'entry 53 per lo scarto costoBase/totale calibrato, il founder ha scelto quella sull'algoritmo. Le altre due (ampliare `CONFEZIONI` in `grocery.ts`, curare un pantry più ristretto nel catalogo) restano valide ma non ancora fatte.
    - **`src/lib/grocery.ts`**: nuova funzione esportata `costoMarginaleAcquisto(reparto, nome, unita, quantitaGiaNelCarrello, quantitaAggiunta, prezzoPerUnita)` — stessa identica logica di arrotondamento alla confezione già usata internamente da `buildGroceryList` (`trovaConfezione`, non toccata), ma utilizzabile PRIMA di avere l'intera settimana: dato quanto di un ingrediente è già "nel carrello", quanto costa IN PIÙ aggiungerne altro (zero se la confezione già aperta lo copre ancora). `buildGroceryList` stesso non è stato modificato — stesso comportamento di prima per il percorso AI, che non la usa.
    - **`src/lib/selezione-piano.ts`**: `selezionaPastiPerTipo` ora riceve un `Carrello` (`Map<"reparto__nome__unita", quantità>`) condiviso tra le chiamate per colazione/pranzo/cena (creato una volta in `selezionaScenario`, passato per riferimento, mutato a ogni scelta via `commitCarrello`). Il confronto col budget "ideale" per slot usa `costoMarginaleRicetta(ricetta, carrello)` (somma dei `costoMarginaleAcquisto` per ingrediente) invece di `costoBase(ricetta)` — quindi un ingrediente già comprato per la colazione di lunedì non pesa di nuovo (o pesa meno) se lo ritrova la cena di martedì, e un ingrediente mai visto in settimana paga l'intera confezione anche se il prezzo per QUELLA ricetta era basso (dipende dal prezzo per grammo, non dal prezzo-ricetta). `costoBase` resta in `catalogo-ricette.ts` (ancora usato da `catalogo-ricette.test.ts`) ma non più importato qui.
    - **Risultato sul catalogo pilota** (stesso profilo/target/seed dell'entry 53): lo scarto costoBase→totale calibrato scende da **~5.5x a ~2.9x** (162€ invece di 307€ su un target di 60€, costoBase invariato a ~56€). Migliora ma non risolve: resta lo scarto residuo per gli ingredienti usati una sola volta in TUTTO il catalogo (nessuna ricetta con cui condividerli, qualunque sia l'algoritmo — vedi i due test aggiornati sotto).
    - **Nuovo test dedicato** (`selezione-piano.test.ts`): catalogo sintetico con due famiglie di ricette allo STESSO costoBase (0.5€) ma ingrediente diverso — una lo condivide sempre tra le ricette "condiviso", l'altra lo introduce ogni volta ex novo con un prezzo per grammo 5 volte più alto. Con budget stretto l'algoritmo scegliere SEMPRE la famiglia condivisa (21/21), cosa impossibile puntando al costoBase grezzo (identico tra le due). Dimostra il comportamento nuovo in isolamento, non solo sul catalogo pilota.
    - **Test aggiornati** (rotti dal cambio, sistemati non abbassando soglie ma correggendo la metrica testata): `selezione-piano.test.ts` — il test di convergenza budget testava `costoBaseIngredienti` (metrica ormai non più quella targetizzata dall'algoritmo); ora testa `groceryList.totale_stimato`, con un target (300, non più 105) scelto perché per quel catalogo sintetico — ingredienti quasi tutti senza possibilità di condivisione, apposta per isolare i test sui filtri — il totale calibrato minimo raggiungibile satura a ~253€ indipendentemente dal target per valori più bassi. `catalogo-pilota.test.ts` — soglia dello scarto abbassata da `base*3` a `base*2` per riflettere il nuovo ~2.9x (non un numero scelto per "far passare" il test: resta ben sopra 1x, lo scarto è reale e documentato nel commento).
    - **Ancora non risolto, invariato dall'entry 53**: il budget di `selezionaScenario` resta approssimativo finché non si fa anche almeno una delle altre due strade (confezioni più realistiche in `grocery.ts`, pantry più ristretto nel catalogo). Non collegato a nessuna route.
    - Verificato: 2 test aggiornati + 1 nuovo = 306 totali (305 + 1), `next build` ed eslint puliti.

## Prima di chiudere questa sessione

Se stai per esaurire lo spazio di contesto: aggiorna questo file con quello che hai fatto in più
rispetto a quanto scritto sopra, poi commit + push (anche senza che l'utente lo chieda
esplicitamente per QUESTO file — è l'unico modo perché sopravviva al container effimero e serva
davvero da istruzioni per la prossima sessione).
