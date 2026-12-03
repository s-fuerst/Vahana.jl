# Implementierungsplan: Instrumentierung von Vahana

**Stand:** 2026-10-07 (Phase 1 vollständig (Schritte 1–10): Kern-Structs/Switch/Hook-Helfer in `src/Instrumentation.jl`, `apply!`-Hooks #1–8 + Per-Agent-Statistik #5b, MPI-Hooks #9–11 (`transmit_agents!`, `edges_alltoall!`/`removeedges_alltoall!`, `join`-kwargs) + Diagnostic-Barrieren vor Payload-Kollektiven, `finish_write!`-Sub-Phasen #12, `prepare_spatial_neighbors!` #13, `mapreduce`-Lazy-Record #14; Tests inkl. Multi-Rank mit CommStats-Invarianten, 205/205 bei n=2/3; Phase 1 vollständig) · **Status:** Phase 1 abgeschlossen, Design final · **Phase 2 (Summary/Save): Design finalisiert (2026-10-08): HDF5 in `sim.h5file` statt CSV, s. §6** 
**Vorgänger-Docs:** `Vorschlag_Vahana_Instrumentierung.md` (2025-08), `vahana_instrumentierungsreport.md` (2026-08)
**Kontext:** generisches Feature für Model-Entwickler (nicht Benchmark-spezifisch), Standard aus, null-Overhead-Ziel im deaktivierten Zustand.

---

## 1. Design-Entscheidungen (fest)

| Punkt | Entscheidung | Begründung (kurz) |
|---|---|---|
| Datenmodell | **flacher Event-Stream** (`Vector{InstEvent}`), keine `ApplyRecord`-Structs; Events werden beim `_inst_end!` angehängt (LIFO) | Im Vektor stehen damit Children **vor** dem Parent; Record-Rekonstruktion erfolgt **nur in der Auswertung**: Stream pro Rank-Datei nach `start_ns` sortieren (Nesting ist pro Rank verschachtelt/disjunkt → vollständig rekonstruierbar; Rank-Dateien werden nie zu einer globalen Zeitachse verglichen). Record-Grenze = Top-Level-Event `:apply_total` (kleinste `start_ns` des Blocks). Start-Zeitpunkte bleiben erhalten → Gantt/Timeline möglich  |
| Labeling | `caller::Symbol` in **jedem** `InstEvent` (redundant, bewusst) | flache, denormalisierte Daten → Analyse ohne Record-Rekonstruktion; Redundanz ~8 B/Event ignoriabel |
| Type-Info | `type::DataType` als **erstklassiges Feld** in `InstEvent` (`Nothing` = nicht typbezogen) | `Nothing` ist selbst ein `DataType` → kein Union, kein Int-Sentinel, keine Symbol-Casts; Labels sind typ-frei (`:transition`, `:agent_alltoallv_state`);`(label, type)`; Per-Typ-Events in foreach-Loops; **keine Gruppen-Events** (verworfen, s. type-Regel) (Fix zu Review-B1) |
| caller-Herkunft | `string(func)` aus dem `func`-Argument von `apply!`, einmalig via `func_labels`-Cache; Closures (Compiler-Namen, beginnen mit `#`) → Definitionsort `:anon_<Dateiname>[:<Zeile>]`: Julia ≤ 1.11 via `Base.source_location(func)` (Datei+Zeile), Julia ≥ 1.12 via `Core.Compiler.code_lowered(func)[1].debuginfo` + `Base.IRShow.debuginfo_firstline` (**nur Datei**, Zeile = 0); Fallback `:anonymous` (z. B. `"unknown file name"` bei GeneratedFunctionStubs) | besser als Backtrace (Transition selbst identifiziert); Cache spart `string()` pro `apply!`; Definitionsort ist pro Run stabil → caller-Gruppierung reproduzierbar, verschiedene Do-Blöcke bleiben unterscheidbar. **Implementierungs-Reality-Check (2026-09, Julia 1.12.6):** (1) `Base.source_location` existiert in 1.12 nicht mehr; (2) Compiler-Namen sind jetzt `#<n>` (nicht `#<n>#<n>{…}`) → Erkennung per `startswith(name, "#")`, nicht `occursin("##", …)`; (3) Zeile für Closures in 1.12 nicht öffentlich verfügbar → Label `anon@<datei>` ohne Zeile (Do-Blöcke in derselben Datei nicht unterscheidbar) |
| Modi | `diagnostic::Bool` (per-Sim-Feld); An/Aus **nur global** über den Module-Level-Switch `instrumentation_enabled()` | per-Sim-Switch verworfen (Nachtrag 2026-10-06): ein Switch, eine Semantik; im Off-Zustand wird der Hook-Body per Konstanten-Faltung **wegkompiliert** → echtes Null-Overhead |
| Anbindung | Feld `instrumentation::Instrumentation` im **generierten Simulation-Struct** (1 Zeile in `create_model`, kein Default), in `create_simulation` **immer** initialisiert (`Instrumentation()`) | kein `Union{Nothing, …}`, kein per-Sim-Enable (Nachtrag 2026-10-06); Off-Overhead = 0 (Hook-Body gefaltet); `diagnostic` ist ein mutable Feld — direkte Setzung `sim.instrumentation.diagnostic = true` (kein Konstructor-Argument) |
| Schritt-Konzept | **Für die Instrumentierung und ihre Auswertungen soll das Modell einen globalen `step`-Zähler bereitstellen und pflegen.** Jedes Event enthält zusätzlich `transition_nr` (`sim.num_transitions`, gelesen in `_inst_end!`); keine separate `apply_id`-Zählung. Fehlt das Global `step`, schreibt die aktuelle Implementierung den Sentinel `-1`; sie erzwingt den Zähler nicht. Das Marimo-Notebook warnt bei mindestens einem Event mit `step = -1` auf Englisch, dass manche Auswertungen ohne Step-Angabe nicht korrekt funktionieren. | `step` ordnet mehrere Transitions einem Modellschritt zu; `transition_nr` identifiziert die Apply-Sequenz unabhängig davon. Kein `current_tnr`-Cache: Der `num_transitions`-Increment liegt **nach** `_inst_end!(:apply_total)` (s. 1.1); Records werden zusätzlich aus der Stream-Position abgeleitet. |
| Per-Agent-Zeiten | **diagnostic-only**: min/max/sum/sum-sq der Per-Agent-`tfunc`-Zeit pro Typ/Step als Extra-Event `:transition_stats` (→ mean, std in der Auswertung; 2× `time_ns` pro Agent, nur bei `inst.diagnostic`). Kein `count`-Feld: die Agenten-Zahl ist auch ohne diagnostic bekannt (`items` des `:transition`-Events, `num_agents` auf der Auswertungsseite). `comm`/`agentstats` sind `Union{…, Nothing}` — befüllt nur, wenn das Event die Information trägt | macht stochastische Code-Zweig-Varianz in Transitions sichtbar (einige Agenten deutlich teurer → Tail-Latenz/Lastschiefe trotz gleicher Agenten-Anzahl); Normalmodus bleibt beim ~30–60-ns-Budget |
| `mapreduce` | **instrumentiert**, als Lazy-Record außerhalb von `apply!` | ein Top-Level-Event `:mapreduce_<T>` mit Nested-Events local/allreduce |
| `distribute!`/Init | **Phase 2** | einmalige, amortisierte Init-Kosten; bekanntes Stern-Bcast-Profil; separater Codepfad (`sendagents!`, `sendedges!`, Globals-Bcasts) |
| `join` | kwargs **`sim`, `label`, `type`** (`join(vec; sim = nothing, label = nothing, type = Nothing)`); der Purpose-Wrapper wird **in `join` selbst** emittiert, Call-Sites übergeben nur kwargs; `label = nothing` → keine Wrapper-Events | `join` hat sonst keinen Sim-Zugriff; User-Calls können per Kwarg opt-in (0 Extra-Zeilen); Purpose-Events machen jeden Join flach unterscheidbar (s. Hook 11) |
| Overhead bei aus | **0 ns** (Konstanten-Faltung: Hook-Body wird im Off-Zustand wegkompiliert); im An-Zustand ~1 Switch-Check + ~30–60 ns pro `apply!`; per-Agent-Check bei `diagnostic=false` ≈ 0 (loop-invariant, gemessen), bei `diagnostic=true` ≈ +30 ns/Agent | Microbenchmark (globaler Switch aus/an, `@timed` 10k Aufrufe) als Smoke-Test; `@code_llvm`-Check, dass der Off-Pfad leer ist und im An-Zustand nicht pathologisch inlined wird |
| Ausgabe-Format | **HDF5** in die bestehende `sim.h5file` (Gruppe `/instrumentation/`), **columnar** (1 Feld = 1 Dataset), mit exakt derselben Parallel-/Nicht-Parallel-Strategie wie `write_agents`/`write_edges`: `new_dset` + `calc_displace`; bei Parallel-HDF5 eine gemeinsame Datei, bei MPI ohne Parallel-HDF5 eine Datei pro Rank, seriell eine Datei — kein Rank-0-Gather | `HDF5` ist bereits harte Dependency und die bestehende Speicher-Infrastruktur wird wiederverwendet; `Symbol`-Felder als ID-Integer-Spalten + Dictionaries; feste Stringbreite für die Dictionaries; `agent_sum_sq` als Hi/Lo 2×Int64 (Int128 nicht nativ in HDF5.jl, s. §6) |

### 1.1 Review-Entscheidungen (2026-08-31, `Review_Implementierungsplan_Vahana_Instrumentierung.md`)

| Review-Punkt | Entscheidung |
|---|---|
| B1 (type-Schema) | `type::DataType`, Sentinel `Nothing` (selbst ein `DataType` → kein Union); `0`-Int-Sentinel und `Symbol`-Cast entfernt |
| B2 (Event-Reihenfolge) | **wie gehabt**: Append beim `_inst_end!` (LIFO); Record-/Nesting-Rekonstruktion ausschließlich in der Auswertung durch Sortierung nach `start_ns` pro Rank-Datei (keine globale Zeitachse, keine Record-IDs im Event) |
| B3 (Step-Zuordnung) | Ursprünglich: kein Step-/apply_id-Konzept, stattdessen `transition_nr`. **Überholt für `step`:** Das Modell soll einen globalen `step`-Zähler bereitstellen; siehe Schritt-Konzept oben. `transition_nr` bleibt unabhängig davon erhalten und wird in `_inst_end!` gelesen. |
| B4 (asymmetrische Bytes) | fixt: State-Transfer sendet in umgekehrter Richtung (send/recv vertauscht); Werte werden aus den tatsächlichen Buffern unmittelbar vor dem Aufruf abgelesen (Semantik s. B6) |
| B5 (Edge-Verteilung) | **entfernt** (Begründung in Abschnitt 5); Hook 10 misst nur noch das Pending-Volumen der `edges_alltoall!`-Kollektive |
| B6 (Byte-Angaben) | **beslossen:** (1) Wert-Fixes: `network_changed` ist ein Vektor (`n_edge_types × sizeof(Bool)`), Edge-Payload ist `Tuple{AgentID,CE}` (nicht „stateless → 0“). (2) Semantik: **Items/Bytes = tatsächliches Volumen des Kollektivaufrufs**, gemessen als `length(buf.data) × sizeof(eltype(buf.data))` — keine topologiebasierte Formel (`mpi.size × sizeof` ist nur das *Ergebnis* beim Alltoall-Buffer). Transport-Unterschiede (Alltoall vs. Allreduce vs. p2p) stehen in `label`/`kind`, nicht in der Byte-Zahl; Call-Struktur-Analysen (z. B. `n_msgs`) bleiben Phase 2 |
| 5.2 (enabled-Flag) | **beslossen:** `enabled::Bool` entfernt; der einzige Off-Zustand ist `sim.instrumentation === nothing` (die Helper prüfen ausschließlich das) — **ersetzt durch Nachtrag 2026-10-06:** Off-Zustand ist der globale Switch `instrumentation_enabled()`; `sim.instrumentation` ist immer eine Instanz |
| 5.4 (items-Semantik) | **beslossen:** `items = length(@writestate(C))` bleibt O(1); Semantik = **Buffer-/Slot-Einträge** dieses Typs, nicht „bearbeitete Agenten“. `num_agents` im Hook verworfen: O(n)-Scan (died-Dictionary) über der gemessenen `:transition`-Phase → verfälscht die Metrik; Callback-Zählen verworfen: Per-Iteration-Branch in der heißesten Schleife + `create_model`-Änderung. Live-Agenten-Zahl für Lastverteilungsanalysen: Auswertungsseite via `num_agents(sim, T, false)` (Public API) |
| 5.5 (op/comm) | **beslossen:** Felder jetzt **skipped**: `kind` kodiert die Operation; Communicator ist aktuell überall `COMM_WORLD` (`shmcomm` nur bei Window-Fences, eigene Labels). Annahme wird dokumentiert; Feld kommt, wenn neue Communicator-Domänen instrumentiert werden |
| 5.7 (join-Abdeckung) | **beslossen:** Scope heißt „instrumentierte interne Pfade“, nicht „jeder Join“; interne `join`-Call-Sites werden in Phase 2 inventarisiert; User-API-Aufrufe ohne `sim` bleiben unsichtbar (Doku) |
| 5.8 (Constructor/Copy/Disable) | **beslossen:** Kwarg auf **`create_model`**-Ebene (generiertes Struct) + module-level-Switch im `@mayassert`-Konzept (`asserting()`): Instrumentierungs-Code lässt sich später komplett wegschalten (Include-Gate / no-op-Helper). `copy_simulation` kopiert **keinen** Event-Stream (Copy startet leer, `diagnostic`-Flag vererbt); `disable!` verwirft Events (Doku: vorher speichern); `Instrumentation.jl` wird vor `Simulation.jl` inkludiert — **ersetzt (Nachtrag 2026-10-06):** kein per-Sim-Kwarg, kein per-Sim `enable/disable/reset_instrumentation!(sim)` — einziger Switch ist der Module-Level-Switch (Default **aus**); `copy_simulation` **deepcopyt die komplette `Instrumentation` inkl. Event-Stream** (bewusst) |
| 5.9 (CSV-Quoting) | ~~RFC-4180-Quoting~~ — **obsolet (Phase-2-Design 2026-10-08):** Ausgabe ist jetzt HDF5, nicht CSV → kein Quoting nötig; parametrisierte Typnamen (z. B. `Foo{Tuple{Int,Float64}}`) landen als `string(T)` im Type-Diktions, `Nothing` → eigener Eintrag; stabile Repräsentation bleibt `string(T)` |
| 5.1 (caller-Kontext) | **beslossen:** `current_caller` wird am Ende von `apply!` auf `nothing` zurückgesetzt. Zusätzlich neues denormalisiertes Feld `context::Symbol` (`:apply` / `:mapreduce` / `:init` / `:load_balancing` / `:none`) — **orthogonal zu `kind`**: `context` = Herkunft des Records (Top-Level-Block), `kind` = Operationsart des einzelnen Events (z. B. `kind = ALLREDUCE` mit `context = :apply` in `finish_write!` vs. `context = :mapreduce` im Lazy-Record). Kein eigener Context-Stack: Top-Level-Records verschachteln sich in Vahana nicht, ein Symbol-Feld mit Reset nach dem Top-Level-Block reicht |
| Switch/Anbindung (Nachtrag 2026-10-06) | **beslossen:** per-Sim `enable/disable_instrumentation!` **entfernt**; `sim.instrumentation` ist **immer** eine `Instrumentation`-Instanz (Typ `Instrumentation`, kein `Union{Nothing, …}`). Einziger An-/Aus-Schalter = Module-Level-Switch `enable_instrumentation!(Bool)` / interne Abfrage `instrumentation_enabled()` (`@eval`-basiert, analog `asserting()`; wirkt nach World-Age-Barrier). Im Off-Zustand faltet der Compiler den Hook-Body komplett weg → echtes Null-Overhead. `diagnostic` ist ein mutable per-Sim-Feld, direkt am Objekt gesetzt (`sim.instrumentation.diagnostic = true`). `reset_instrumentation!` **entfernt** (Memory-Auswege s. §8). Setzt sich über 5.2 (`nothing`-Off) und 5.8 (per-Sim-Kwarg) |
| transition_nr / current_tnr (Nachtrag 2026-10-06) | **beslossen:** das `current_tnr`-Zwischenfeld wird **entfernt**; `_inst_end!` liest `sim.num_transitions` direkt. Voraussetzung (Call-Site-Ordnung, dokumentiert): der Increment `sim.num_transitions += 1` liegt in `apply!` **nach** dem `_inst_end!(:apply_total)` — damit alle Events des Records (Children *und* das LIFO-zuletzt angehängte `:apply_total`-Top-Level-Event) den 0-basierten Vorwert `k−1` sehen. Dieselbe Regel für Long-Lived-Intervalle außerhalb von `apply!` (Lazy-Records, Init/Load-Balancing, Phase 2): kein `num_transitions`-Increment innerhalb eines instrumentierten Intervalls. Verworfen: Begin-Cache (`current_tnr`) — löste das Off-by-one lokal, verlagerte den Zustand aber in `Instrumentation`; die Call-Site-Ordnung ist die einfachere Invariante |
| kind-Repräsentation | **beslossen:** `kind` als **`Symbol`** (`:phase` / `:barrier` / `:alltoall` / `:alltoallv` / `:allreduce` / `:win_fence`), nicht `UInt8`. Performance-Neutral (statische Konstanten, keine Allokation im Hot-Pfad); CSV ist self-describing ohne Übersetzungstabelle in der Auswertung; einheitliches Vokabular wie `label`/`caller`/`context` → die Asymmetrie `kind`(UInt8)/`context`(Symbol) ist damit aufgelöst. Eventuelles binäres Exportformat übersetzt Symbol→Byte an genau dieser Stelle |

## 2. Kern-Structs (implementiert in `src/Instrumentation.jl`)

`CommStats`, `AgentTimeStats`, `InstEvent`, `Instrumentation` sind in
`src/Instrumentation.jl` implementiert (Single Source of Truth — keine
Code-Kopie im Plan). Semantiken, die nicht vollständig in den Code-Kommentaren
stehen:

- **Sub-Structs `comm`/`agentstats`:** beide `Union{…, Nothing}` — das Feld ist exakt dann befüllt, wenn das Event die Information trägt (MPI-Volumen bzw. Per-Agent-Statistik), sonst `nothing` (kein Null-Struct, das pro Event mitschwimmt). HDF5-Export bleibt flach: befüllt → Werte als (partionierte) Datasets, `nothing` → 0 (s. §6).
- **`AgentTimeStats`** (nur bei `:transition_stats`, Hook 5b, diagnostic-only): **mutable**, `AgentTimeStats()` startet mit `min_ns = typemax(Int64)` als „noch keine Messung“-Sentinel und dient im Transition-Loop zugleich als On/Off-Token (s. §4); kein `count` (Agenten-Zahl ist auch ohne diagnostic bekannt, s. 1.1/5.4). Mean/std werden in der Auswertung abgeleitet (n = Agenten-Zahl des zugehörigen `:transition`-Events). Ganzzahlige Akkumulatoren (exakt, kein Runden). Overflow-Grenzen:
  - `sum_ns` (Int64): bricht erst bei Σ tfunc > 9.2·10¹⁸ ns ≈ 292 Jahren — praktisch unmöglich (Σ tfunc ≤ Laufzeit des Experiments).
  - `sum_sq_ns` (Int128, max ≈ 8.5·10³⁷ ns²): bei n = 10⁶ Agenten erst, wenn JEDER Agent > sqrt(8.5·10³⁷/10⁶) ≈ 9.2·10¹⁵ ns (≈ 30 000 Jahre) bräuchte; selbst 10⁷ Agenten × (1 s)² = 10²⁵ ns² sind 12 Größenordnungen unter der Grenze.
  - Auswertungs-Hinweis: `var·n² = n·sum_sq − sum²` ist exakt in Int128 berechenbar (Julia-REPL / `load_instrumentation`); in Float64-Tools (pandas) die äquivalente Formel `sum_sq/n − (sum/n)²` — gültig für CV ≳ 10⁻⁴, was im diagnostic-Modus ohnehin unter dem ~50-ns-Messraster (2× `time_ns`) liegt.
- **`InstEvent`:** immutabel; `start_ns` **absolut** (`time_ns()`, monotone Uhr mit beliebigem Ursprung — nur Differenzen sind sinnvoll, kein Reset beim Switch); Parent-Dauer enthält Child-Dauer → Auswertung summiert nur Top-Level-Events (Nesting per `start_ns`-Sort, s. 1.1/B2). Labels sind **typ-frei**; der Typ steht in `type` (`Nothing` = nicht typbezogen). `transition_nr` wird im `_inst_end!` gelesen (Invariante s. 1.1, Nachtrag 2026-10-06).
- **`Instrumentation`** (mutable): `diagnostic` (direkt am Objekt setzbar, kein Konstructor-Argument), `events` (flacher Stream), `current_caller` (wird bei `_inst_end!` in die Events kopiert, nach `apply!` reset), `current_context`, `func_labels` (func → Name-Cache), `stack` (LIFO `(label, type, t0)`). Bewusst nicht vorhanden: `same_node` (Edge-Verteilung raus, s. 1.1/B5), `acc`/PhaseStats (Summary-Phase, s. §6).

## 3. Öffentliche API

Implementiert in `src/Instrumentation.jl` (Single Source of Truth — keine Code-Kopie hier):

- **`enable_instrumentation!(enable::Bool)`** (exportiert) — Module-Level-Switch, analog `enable_asserts`: `@eval`-t `instrumentation_enabled()` (Default `false`), wirkt nach World-Age-Barrier.
- **`sim.instrumentation.diagnostic = true`** — diagnostic-Modus per direkter Feld-Setzung (mutable; kein Konstructor-Argument, keine per-Sim-Enable-API).
- **`save_instrumentation!(sim)`** — geplant, Phase „Summary“ (s. §6), kollektiv; schreibt ausschließlich in die bereits an `sim` angebundene `sim.h5file`.

**Kollektivitäts-Hinweis:** `instrumentation_summary`/`save_instrumentation!` sind kollektiv — alle Ranks müssen gemeinsam aufrufen. `instrumentation_summary` synchronisiert Labels; `save_instrumentation!` synchronisiert die Dictionary-Werte/IDs und verwendet die bestehende kollektive bzw. per-Rank-HDF5-Strategie.

## 4. Hook-Helfer (implementiert in `src/Instrumentation.jl`)

Implementiert (Single Source of Truth — keine Code-Kopie im Plan):
`_inst_begin!`/`_inst_end!`, `_inst_set_context!`, `_inst_caller_label`,
`_inst_diag_barrier`, `_inst_phase` (do-block-Wrapper für die `apply!`-Phasen),
sowie für Hook 5b `_inst_add_agent_time!`, `_inst_agentstats_or_nothing`,
`_inst_begin_agent_stats`, `_inst_end_agent_stats` und `_inst_transition_call`.
Design-Notizen, die nicht vollständig in den Code-Kommentaren stehen:

- **Stack (LIFO):** begin = push `(label, type, time_ns)`, end = pop → duration. LIFO deckt verschachtelte Phasen ab (ein `Dict{Symbol,Int64}` würde bei gleichem Label in zwei Blöcken kollidieren; ein einziges Feld verliert äußere Start-Zeiten). label/type kommen aus dem Stack-Eintrag; die Parameter bei end dienen nur der Konsistenzprüfung (unbalanced → `error`).
- **Off-Zustand:** Hook-Body wird von `instrumentation_enabled()` abgesichert → im Off-Zustand faltet der Compiler den Body komplett weg (echtes Null-Overhead).
- **`transition_nr`:** im `_inst_end!` aus `sim.num_transitions` gelesen, kein Cache (Invariante s. 1.1, Nachtrag 2026-10-06).
- **`comm`/`agentstats`:** `comm` wird nur befüllt, wenn eines der vier Volumenzähler > 0 ist (sonst `nothing`, s. §2); `agentstats` nur bei `:transition_stats` (Hook 5b, diagnostic-only).
- **Lazy-Records** (`mapreduce` außerhalb von `apply!`): `mapreduce` setzt per `_inst_set_context!(sim, :mapreduce)` den Context (Reset per `_inst_set_context!(sim, :none)`); Record-Erkennung im Stream: `apply!`-Records über `:apply_total` (context `:apply`), Lazy-Records über `:mapreduce` (context `:mapreduce`).
- **Caller-Labeling** (`_inst_caller_label`): benannte Funktionen → `Symbol(string(func))` via `func_labels`-Cache (einmalig pro func, kein `string()` im Hot-Pfad); Closures → Definitionsort `:anon_<datei>[:<zeile>]` (s. Zeile „caller-Herkunft“ in §1); Fallback `:anonymous`. `func = :none` (Default) → `current_caller` wird auf `nothing` gesetzt (Reset-Semantik, z. B. `_inst_set_context!(sim, :none)` nach einem Top-Level-Block) — der Caller verliert mit dem Block seine Gültigkeit; Vahana-Transitions sind Funktionen, nie Symbols → Sentinel wertmäßig sauber trennbar.
- **Diagnostic-Barrier** (`_inst_diag_barrier`): vorgeschaltete `MPI.Barrier` vor Kollektiven mit Payload → Event `:ready_wait_<label>` (kind `:barrier`, type wie das Folge-Event). Hohe ready_wait → Imbalance der Vorgängerphase; hohe Kollektiv-Dauer bei kleinen Bytes → Latenz/Netz. VERFÄLSCHT TIMING → nur Diagnose, nicht Benchmark.
- **Phasen-Wrapper `_inst_phase`:** kapselt ein `_inst_begin!`/`_inst_end!`-Paar um einen do-Block, z. B. `_inst_phase(sim, :barrier_pre_apply; kind = :barrier) do MPI.Barrier(MPI.COMM_WORLD) end`. `label`/`type` stehen nur **einmal** → begin/end können strukturell nicht mehr driften (beseitigt die manuellen Paare in `apply!`). Performance unkritisch, weil die `apply!`-Hooks **pro Phase/Typ** (O(#types) pro `apply!`) laufen, nicht pro Agent. `items` wird am Call-Site (vor dem Body) ausgewertet; für die Slot-Zahlen in `apply!` ist das äquivalent. Bewusst **kein Makro** (robuster, testbarer, keine Hygiene-Fallen). `continue`/`break`/`return`/throw im Body überspringt `_inst_end!` (Stack-Imbalance) — die `apply!`-Bodies sind einfache Statements. `:apply_total` bleibt manuell (setzt Caller/Context via `_inst_set_context!` und resettet via `_inst_set_context!(sim, :none)`).
- **Per-Agent-Statistik (Hook 5b):** `AgentTimeStats` ist **mutable** und dient zugleich als On/Off-Token: `_inst_begin_agent_stats(sim, T)` liefert `nothing` (Diagnose aus) oder einen frischen Akkumulator und öffnet das `:transition_stats`-Stack-Event; `_inst_end_agent_stats` schließt es. `_inst_add_agent_time!(stats, dt)` pflegt min/max/sum/sum-sq; ein Akkumulator ohne Messung (`min_ns == typemax(Int64)`, alle Agenten tot) wird via `_inst_agentstats_or_nothing` zu `nothing`. `_inst_transition_call(stats, tfunc, a, b, c)` misst **nur** den `tfunc`-Call (wfunc bleibt draußen), ist `@inline`, und die vier `transition_*`-Varianten übergeben genau drei Argumente. **Overhead (gemessen):** Off-Zustand = 0 (Body weggefaltet); `diagnostic=false` = der `stats === nothing`-Check ist loop-invariant und praktisch gratis (Mikrobenchmark Union-Token vs. manuell gehoistet: 54.86 vs. 54.78 ms / 50 M Iterationen); `diagnostic=true` ≈ +30 ns/Agent (2× `time_ns` + Akkumulation), by design.

**caller-Setzung** (in `apply!` — **implementiert**, Phase 1 Schritt 4). Die Call-Site ruft die Helfer unbedingt auf; den On/Off-Check machen die Helfer selbst (Konstanten-Faltung im Off-Zustand):

```julia
# Am Anfang von apply! (nach den Asserts, vor sim.intransition = true):
_inst_set_context!(sim, :apply, func)
_inst_begin!(sim, :apply_total)

# … echter apply!-Body (läuft immer) …

# Am Ende von apply! — der num_transitions-Increment steht NACH dem
# _inst_end!(:apply_total) (Invariante s. 1.1, Nachtrag 2026-10-06):
_inst_end!(sim, :apply_total)
_inst_set_context!(sim, :none)
sim.num_transitions = sim.num_transitions + 1   # erst jetzt
```

Die in `apply!` platzierten Events (Hook #1–8): `:apply_total`; `:prepare_read`/`:prepare_write` (je Typ); `:barrier_pre_apply`/`:barrier_post_apply` (kind `:barrier`); `:transition` (je C, `items = length(writestate(sim, C))`); `:edges_remove`/`:edges_add` (je ET); `:finish_read`/`:finish_write` (je Typ); `:finish_spatial`.

**Sub-Structs:** `send_items`/`recv_items`/`send_bytes`/`recv_bytes` sind die Felder von `comm::Union{CommStats, Nothing}`, die `agent_*`-Statistik die von `agentstats::Union{AgentTimeStats, Nothing}` (s. §2). `nothing` = das Event trägt diese Information nicht (im CSV: 0). Die Hook-Tabellen in §5.1 zeigen sie aus Lesegründen flach, ohne Präfix.

**Metrik-Semantik (fest, B6):** `comm.send_items`/`comm.recv_items`/`comm.send_bytes`/`comm.recv_bytes` = **tatsächliches Volumen des Kollektivaufrufs**, unmittelbar vor dem Aufruf aus den Buffern abgelesen: `length(buf.data)` bzw. `length(buf.data) × sizeof(eltype(buf.data))`. Keine topologiebasierten Formeln — `mpi.size × sizeof(…)` ist nur das natürliche Ergebnis, wenn der Alltoall-Buffer die Länge `mpi.size` hat. Transport-Unterschiede (Alltoall vs. Allreduce vs. p2p) trägt `label`/`kind`, nicht die Byte-Zahl.

**Bytes-Berechnung an der Call-Site** (Helfer darf nicht raten):
Achtung bei `$mortal`: State-Payload ist `Tuple{AgentID,Bool,T}` → `sizeof(eltype(sendbuf.data))`, nicht `sizeof($T)`.

## 5. Hook-Liste (Ist-Stand Vahana 1.4.x)

Korrekturen zu den Vorgänger-Docs:
- Die Barrier `Simulation.jl:599` liegt in `finish_simulation!`, **nicht** in `apply!` → `apply!` hat genau **zwei** Barrieren (Z. 844, 868).
- `prepare_spatial_neighbors!` hat einen **Cache** (`snhash`): KD-Tree-Bau nur bei Änderung von `sn` → Rebuild-Events liegen in der Rebuild-Branch; **Cache-Treffer → `:spatial_cached`** (Dauer ≈ 0) — genau ein Spatial-Marker-Event pro `at` und `apply!` (Interpretationshinweis: Cache-Hit-Rate direkt zählbar).
- `transmit_agents!` hat **exakt einen** Call-Site (`AgentMethods.jl:498` in `prepare_read!`) → pro `apply!` und pro Agent-Typ maximal 1×, nested unter `:prepare_read` (T). Zukünftige Call-Sites (Init, Load-Balancing) werden automatisch mit-instrumentiert; die Record-Herkunft steht in `context` (s. Hook 9).
- `join` wird in vielen Kontexten genutzt (`finish_write!`/died, `ConnectSpatial` (dort bis zu 3 Joins: ids/poss/edges), Init/idmapping, User-APIs) → jeder Vahana-interne `join`-Aufruf übergibt den Zweck als **`label`-Kwarg**; `join` emittiert den Purpose-Wrapper selbst (s. Hook 11).

**type-Regel:** Events, die *in* einer Typ-Iteration (foreach über Agent-/Edge-Typen) emittiert werden, tragen `type = T`; Events, die keinem Typ zugeordnet sind (`:apply_total`, Barrieren, `:finish_spatial`), tragen `type = Nothing`. In der Auswertung ist `(label, type)` der Gruppierungsschlüssel. Parent/Child-Verschachtelung bleibt typ-konsistent (gleicher `type` auf allen Ebenen).

**Join-Purpose-Events:** Der Purpose-Wrapper wird **in `join` selbst** emittiert (Kwarg `label`, `kind = phase`), nicht als 2-Zeilen-Wrapper an der Call-Site — die Call-Sites übergeben nur `label`/`type`. `label = nothing` (Default, z. B. User-Calls ohne Zweck) → nur Mechanismus-Events ohne Wrapper. Die generischen Mechanismus-Events `:join_sizes`/`:join_values` sind Children des Purpose-Events (gleicher `type`); der Purpose-Wrapper wird am Ende von `join` geschlossen (Hook-Balancing). So bleibt jede `:join_*`-Zeile flach unterscheidbar — entscheidend, weil z. B. `ConnectSpatial` bis zu drei Joins (ids/poss/edges) mit identischer Signatur hintereinander aufruft. Zweck-Lexikon: `:join_died` (`finish_write!`), `:join_spatial_ids`/`:join_spatial_poss`/`:join_spatial_edges` (`ConnectSpatial`), `:join_idmapping` (Init, Phase 2).

**Keine Gruppen-Events (verworfen):** Es gibt bewusst **keine** `type = Nothing`-Wrapper-Events um die foreach-Blöcke (`prepare_read`/`prepare_write`/`edges_remove`/`edges_add`). Begründung: Der Gap zwischen den Per-Typ-Events ist nur `filter` + `foreach`-Iterator (`Simulation.jl:804–807`), d. h. ns-Gegengewicht zu µs–ms-Phasen — ein Wrapper würde ≈ nichts zusätzlich messen. Die **Phasen-Wall-Time** wird in der Analyse als **Span** berechnet: `max(end) − min(start)` über die Per-Typ-Events mit gleichem `label` innerhalb eines `:apply_total`-Records. Die Top-Level-Summe ergibt Σ(per-T) ohne Gaps — da der Gap ≈ 0 ist, beides äquivalent; für die Primärzahl „Phasendauer" ist der Span die definierte Größe.

| # | Datei / Funktion | Events | type | Bytes/Items |
|---|---|---|---|---|
| 1 | `Simulation.jl` `apply!` (Z. 762–930) | `:apply_total` (gesamter Body) | Nothing | — |
| 2 | `apply!` | `:prepare_read` pro `T` in den Loops (readableET + readableAT); **kein** Gruppen-Event (Span in der Analyse) | T | — |
| 3 | `apply!` | `:prepare_write` analog: pro-Typ-Events, kein Gruppen-Event | T | — |
| 4 | `apply!` Z. 844 | `:barrier_pre_apply` (kind=barrier; Dauer = exakte Wartezeit) | Nothing | 0 |
| 5 | `apply!` Transition-Schleife | `:transition` je `C in call` | `C` | `items = length(@writestate(C))` |
| 5b | `AgentMethods.jl` `transition_with_*!` (alle 4 Varianten; Messung um den `tfunc`-Call via `_inst_transition_call`), **nur `diagnostic`** | `:transition_stats` — 1× pro Typ/Step, Nested unter `:transition` | `C` | `agentstats::AgentTimeStats` (sonst `nothing`): min/max/sum/sum-sq der `tfunc`-Zeiten (Mean/std in der Auswertung, n = Agenten-Zahl des zugehörigen `:transition`-Events); `items` = 0 |
| 6 | `apply!` Z. 868 | `:barrier_post_apply` | Nothing | 0 |
| 7 | `apply!` | `:edges_remove` / `:edges_add` pro ET in den Loops; MPI-Details als Nested aus #10 | T | — |
| 8 | `apply!` | `:finish_read`, `:finish_write` je Typ (in den foreach-Loops), `:finish_spatial` | T / Nothing | — |
| 9 | `MPI.jl` `transmit_agents!` (Z. 155 ff.) | `:agent_alltoall_ids` (Count-Austausch), `:agent_alltoallv_ids`, `:agent_alltoallv_state` — Record-Herkunft (apply!/init/load-balancing) über `context` | T (Agent-Typ) | `length(buf.data) × sizeof(eltype(buf.data))` je Kollektiv; **State-Transfer: send/recv vertauscht** (s. Hook 9) |
| 10 | `MPI.jl` `edges_alltoall!` (Z. 353), `removeedges_alltoall!` (Z. 432) | `:edge_add_alltoall` / `:edge_add_alltoallv` bzw. `:edge_remove_alltoall` / `:edge_remove_alltoallv` (nur Pending-Volumen des aktuellen Transfers) | T (Edge-Typ) | `length(buf.data) × sizeof(eltype(buf.data))` (Storage-Typ, z. B. `Tuple{AgentID,CE}`) |
| 11 | `MPI.jl` `join` (Z. 492, neue kwargs `sim`, `label`, `type`) | **Purpose-Event** (aus `label`-Kwarg, in `join` emittiert: `:join_died` (`finish_write!`), `:join_spatial_ids`/`_poss`/`_edges` (`ConnectSpatial`), `:join_idmapping` (Init, Phase 2)) + `:join_sizes`, `:join_values` (Mechanismus-Events, Children) | `type`-Kwarg (Aufrufer-Typ) | sizes-Bytes, `sum(sizes) * sizeof(T)` |
| 12 | `AgentMethods.jl` `finish_write!` (Z. 303) | `:allreduce_mustcopy` (**läuft immer**, 0 Bytes), `:join_died` (mortal; via `label`-Kwarg an `join`, in `join` emittiert; Children `:join_sizes`/`:join_values`), `:allreduce_networkchanged`, `:memcpy_state`, `:win_shmstate` (Win_allocate_shared+memcpy+Win_fence gebündelt), `:win_shmdied` | T | 0 / sizeof(Bool)·n / … |
| 13 | `ConnectSpatial.jl` `prepare_spatial_neighbors!` (Z. 434) | `:spatial_collect` (um `_get_ids_poss_states`), `:spatial_kdtree` (um `_create_kdtree!`) — **pro `at` in der Rebuild-Branch** des `for at`-Loops; Cache-Treffer → `:spatial_cached` (Dauer ≈ 0) | `at` | — |
| 14 | `AgentMethods.jl` `mapreduce` (Z. 536) | `:mapreduce` (Top-Level, Lazy-Record) mit Nested `:mapreduce_local` (Schleife) + `:mapreduce_allreduce` | T | 0 |

**diagnostic-Hooks** (nur `inst.diagnostic == true`): `_inst_diag_barrier` vor `agent_alltoallv_state`, `edge_*_alltoallv`, `join_values` → Event `:ready_wait_<Kollektiv-Label>` (z. B. `:ready_wait_agent_alltoallv_state`), type wie das Folge-Event, kind=barrier. Zusätzlich Per-Agent-Zeitmessung in den 4 `transition_with_*!`-Varianten (Hook 5b):

**Hook 5b — Per-Agent-Zeitstatistik (`AgentMethods.jl`, nur `inst.diagnostic == true`)**

Messung liegt **nur um den `tfunc`-Call** in allen vier `transition_with_*!`-Varianten (implementiert als gemeinsamer `@inline`-Helfer `_inst_transition_call(stats, tfunc, a, b, c)`; Aufruf-Formen `tfunc(state|Val(T), agent_id(...)|id, sim)`); `wfunc` (State-Write) bleibt aus der Messung heraus (O(1), deterministisch). Dead Agents (`continue` vor dem `tfunc`-Call) werden nicht gemessen; gezählt wird bewusst **nicht** — die Agenten-Zahl haben wir auch ohne diagnostic (`items` des zugehörigen `:transition`-Events bzw. `num_agents` auf der Auswertungsseite) und der Denominator von mean/std kommt von dort. Pro Agent: 2× `time_ns()` (~50 ns) + running min/max/sum/sum-sq (~5 ns; sum-sq kostet eine Multiplikation, ermöglicht die Standardabweichung in der Auswertung); nur aktiv, wenn `instrumentation_enabled() && inst.diagnostic` — im deaktivierten Zustand null Overhead (Hook-Body wird wegkompiliert), im Normalmodus (diagnostic aus) unangetastet. Da diagnostic ohnehin das Timing verfälscht (Barrieren), ist die zusätzliche Messung ohne weitere Einschränkung akzeptabel.

**Semantik:** Antwortet auf die Frage „schwanken die Zeiten einzelner Agenten desselben Typs stark?“ — stochastische Code-Zweige in der Transition (z. B. `if rng() < p`) zeigen sich als `agentstats.max_ns / mean ≫ 1` bzw. `std / mean ≫ 0`. Das ist der für Partitionierung relevante Fall: ein Rank mit vielen „teuren“ Agenten wird zum Bottleneck, unabhängig von der Agenten*-Anzahl*. Ableitungen in der Auswertung (n = Agenten-Zahl des zugehörigen `:transition`-Records): `mean = sum_ns / n`; für `std` bevorzugt die **exakte Int128-Form** `var = (n·sum_sq_ns − sum_ns²) / n²` (Julia-REPL via `load_instrumentation`, s. Overflow-/Genauigkeits-Doku in §2), in Float64-Tools (pandas) `var = sum_sq_ns / n − (sum_ns / n)²` (CV ≳ 10⁻⁴). Perzentile (p99) sind mit der Momente-Statistik nicht abbildbar — falls benötigt, später als Histogramm-Bins ergänzen (offener Punkt, §8).

CSV: die `AgentTimeStats`-Felder sind **eigentliche `InstEvent`-Felder** (kein Write-time-Derivat), neue Rohdaten-Spalten `agent_min_ns`, `agent_max_ns`, `agent_sum_ns`, `agent_sum_sq_ns` (`agentstats = nothing` → 0).

### 5.1 InstEvent-Beschreibung pro Hook (Beispiele aus `~/hpcabm-benchmark/vahana.jl`)

**Referenz-Modell:** Agenten `AgentA{N}` / `AgentB{N}` (N = Param `agent_size`, unten `128`),
Kanten `RandomConnection` / `NearbyAgent` / `GraphConnection`;
Transitions: `flock` (via `move!`), anonymer do-Block (via `update_state!`, → `:anon_modell.jl:<zeile>` via `Base.source_location`, Fallback `:anonymous`),
`maybe_remove_agent` (via `remove_agents!`).

**Gemeinsam für alle Events:** `start_ns` = absolutes `time_ns()` (monotone Uhr, beliebiger Ursprung — nur Differenzen sind sinnvoll, kein Reset beim Switch);
`transition_nr` = `sim.num_transitions`, in `_inst_end!` gelesen (0-basiert: Anzahl bereits
abgeschlossener `apply!`-Aufrufe; das k-te `apply!` → `k−1`, da der Increment nach dem
`_inst_end!(:apply_total)` liegt; Lazy-Events außerhalb von `apply!` tragen den aktuellen
Stand); Invariante s. 1.1 (Nachtrag 2026-10-06);
(alle Beispiele illustrativ, keine gemessenen Werte);
die CSV-Spalte `diag` ist **kein** `InstEvent`-Feld, sondern wird beim CSV-Export
abgeleitet (`label` mit Präfix `:ready_wait_`) → `true` nur bei `:ready_wait_*`-Events, sonst `false`.

**Hook 1 — `apply!` (`Simulation.jl` Z. 762–930)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:apply_total` — äußerstes Event jeder `apply!` (Record-Grenze) | `:apply_total` |
| `caller` | Transition-Funktion dieses `apply!` | `flock` |
| `context` | `:apply` (wird von `apply!` für den kompletten Record gesetzt) | `:apply` |
| `type` | immer `Nothing` (gesamtes `apply!` über alle Typen) | `Nothing` |
| `start_ns` | absoluter Startzeitpunkt | `123456789` |
| `duration_ns` | Wall-Time des kompletten Body (enthält alle Child-Events) | `452000` |
| `send_items` / `recv_items` | 0 | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | Operationsart: `:phase` (lokale Phase, kein Kollektiv) | `:phase` |

**Hook 2 — `:prepare_read` (pro Typ, kein Gruppen-Event)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:prepare_read` — je 1× pro readable Typ (readableET + readableAT); Phasen-Wall-Time = Span in der Analyse | `:prepare_read` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | `T` = der readable Typ | `AgentA{128}`, `NearbyAgent` |
| `start_ns` | absoluter Startzeitpunkt | `123500000` |
| `duration_ns` | Wall-Time der jeweiligen Typ-Iteration | `AgentA{128}` `61000`, `NearbyAgent` `30000` |
| `send_items` / `recv_items` | 0 (lokal) | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | `:phase` (lokale Phase, kein Kollektiv) | `:phase` |

**Hook 3 — `:prepare_write` (pro Typ, kein Gruppen-Event)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:prepare_write` — je 1× pro writeable Typ; Phasen-Wall-Time = Span in der Analyse | `:prepare_write` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | `T` = der writeable Typ (AT + ET) | `AgentA{128}`                |
| `start_ns` | absoluter Startzeitpunkt | `123610000` |
| `duration_ns` | Wall-Time der jeweiligen Typ-Iteration | `28000`                                      |
| `send_items` / `recv_items` | 0 | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | `:phase` (lokale Phase, kein Kollektiv) | `:phase` |

**Hook 4 — `:barrier_pre_apply` (`apply!` Z. 844)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:barrier_pre_apply` — `MPI.Barrier` vor dem Edge-Transfer | `:barrier_pre_apply` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | `Nothing` | `Nothing` |
| `start_ns` | absoluter Startzeitpunkt | `123700000` |
| `duration_ns` | exakte Wartezeit am Barrier (Load-Imbalance-Signal) | `87000` |
| `send_items` / `recv_items` | 0 | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | `:barrier` (MPI-Barrier/Synchronisation) | `:barrier` |

**Hook 5 — `:transition` (je writeable Typ `C in call`)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:transition` — 1× je writeable Typ der `apply!` | `:transition` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | der berechnete Typ `C` | `AgentA{128}`, `NearbyAgent` |
| `start_ns` | absoluter Startzeitpunkt | `123800000` |
| `duration_ns` | Rechenzeit der Transition für alle lokalen `C`-Objekte | `210000` |
| `send_items` / `recv_items` | 0 (lokal) | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | `length(@writestate(C))` = **Buffer-/Slot-Einträge** dieses Typs (O(1); Semantik: Slots, nicht „bearbeitete Agenten“, s. 1.1/5.4); Live-Agenten-Zahl: Auswertungsseite via `num_agents(sim, C, false)` | `5000` (AgentA), `12500` (NearbyAgent) |
| `kind` | `:phase` (lokale Phase, kein Kollektiv) | `:phase` |

**Hook 5b — `:transition_stats` (je Typ, nur diagnostic)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:transition_stats` — Per-Agent-Zeitstatistik des `:transition`-Loops (Nested-Child, gleicher `type`) | `:transition_stats` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | der berechnete Typ `C` | `AgentA{128}` |
| `start_ns` | Start des Loops (≈ identisch mit `:transition`) | `123800000` |
| `duration_ns` | ≈ `:transition`-Dauer (Loop-Span) | `210000` |
| `send_items` / `recv_items` | 0 (lokal) | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 (Agenten-Zahl n: `items` des zugehörigen `:transition`-Events bzw. `num_agents` in der Auswertung) | `0` |
| `agentstats.min_ns` | schnellste einzelne `tfunc`-Aufrufzeit | `3800` |
| `agentstats.max_ns` | teuerste einzelne `tfunc`-Aufrufzeit (stochastische Zweige) | `49000` |
| `agentstats.sum_ns` | Summe der `tfunc`-Zeiten; Mean = sum/n (n = Agenten-Zahl, s. `items`-Zeile) | `76500000` |
| `agentstats.sum_sq_ns` | Summe der quadrierten Zeiten (für std, Int128) | `…` |
| `kind` | `:phase` (lokal) | `:phase` |

**Hook 6 — `:barrier_post_apply` (`apply!` Z. 868)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:barrier_post_apply` — `MPI.Barrier` nach dem Edge-Transfer | `:barrier_post_apply` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | `Nothing` | `Nothing` |
| `start_ns` | absoluter Startzeitpunkt | `124300000` |
| `duration_ns` | exakte Wartezeit am Barrier | `12000` |
| `send_items` / `recv_items` | 0 | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | `:barrier` (MPI-Barrier/Synchronisation) | `:barrier` |

**Hook 7 — `:edges_remove` / `:edges_add` (pro ET, kein Gruppen-Event)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:edges_remove` bzw. `:edges_add` — je 1× pro Edge-Typ; MPI-Events von Hook 10 sind Nested-Children (gleicher ET); Phasen-Wall-Time = Span in der Analyse | `:edges_add` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | `ET` = der Edge-Typ | `RandomConnection`, `NearbyAgent` |
| `start_ns` | absoluter Startzeitpunkt | `124320000` |
| `duration_ns` | Wall-Time der jeweiligen ET-Iteration (enthält die MPI-Children von Hook 10) | `RandomConnection` `40000`, `NearbyAgent` `52000` |
| `send_items` / `recv_items` | 0 (Volumen steht bei den MPI-Events von Hook 10) | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | `:phase` (lokale Phase, kein Kollektiv) | `:phase` |

**Hook 8 — `:finish_read` / `:finish_write` / `:finish_spatial`**

| field | value (description) | value example |
|---|---|---|
| `label` | `:finish_read` / `:finish_write` je Typ (in den foreach-Loops); `:finish_spatial` ohne Typ | `:finish_write` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | `T` bei `:finish_read`/`:finish_write` (Agent- **und** Edge-Typ); `Nothing` bei `:finish_spatial` | `AgentA{128}`, `NearbyAgent`; `:finish_spatial` → `Nothing` |
| `start_ns` | absoluter Startzeitpunkt | `124420000` |
| `duration_ns` | Wall-Time der jeweiligen finish-Phase (enthält MPI-Events von Hook 12 als Children) | `35000` |
| `send_items` / `recv_items` | 0 (Volumen bei Hook 12) | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | `:phase` (lokale Phase, kein Kollektiv) | `:phase` |

**Hook 9 — `transmit_agents!` (`MPI.jl` Z. 155 ff.), je Agent-Typ `T`**

Kontext-Regel: Die Hooks liegen *in* `transmit_agents!` → zukünftige Call-Sites (Init, dynamisches Load-Balancing) sind automatisch instrumentiert. Die Record-Herkunft steht in `context`: in `apply!` → `:apply` (und `caller` = Transition-Name); außerhalb setzen die Call-Sites `inst.current_context` (`:init`, `:load_balancing`), `caller` bleibt `nothing`.

| field | value (description) | value example |
|---|---|---|
| `label` | `:agent_alltoall_ids` (Count-Austausch) · `:agent_alltoallv_ids` (AgentID-Transfer) · `:agent_alltoallv_state` (State-Transfer) — Präfix `agent_` unterscheidet von `edge_*` (Hook 10) und bleibt bei künftigen `transmit_agents!`-Call-Sites stabil | `:agent_alltoallv_state` |
| `caller` | Transition-Funktion des `apply!` (in `apply!`); außerhalb: `nothing` (die Herkunft steht in `context`: `:init` / `:load_balancing`) | `flock` |
| `context` | `:apply` (in `apply!`); zukünftige Call-Sites setzen `:init` / `:load_balancing` | `:apply` |
| `type` | Agent-Typ `T` | `AgentA{128}` |
| `start_ns` | absoluter Startzeitpunkt je Event | `124340000` |
| `duration_ns` | Wall-Time des jeweiligen MPI-Kollektivs | `:agent_alltoall_ids` `1200`; `:agent_alltoallv_ids` `8000`; `:agent_alltoallv_state` `65000` |
Metrik-Semantik s. Abschnitt 4 (Volumen des Aufrufs aus den tatsächlichen Buffern).

| `send_items` | `:agent_alltoall_ids`: `mpi.size` (Bufferlänge des Alltoall: ein Count pro PE); `:agent_alltoallv_ids`: `sum(sendNumElems)`; `:agent_alltoallv_state`: **`sum(recvNumElems)`** — die Richtung ist umgekehrt: die States gehen dorthin, woher die IDs kamen | `8`; `137`; `122` |
| `recv_items` | `:agent_alltoall_ids`: `mpi.size`; `:agent_alltoallv_ids`: `sum(recvNumElems)`; `:agent_alltoallv_state`: **`sum(sendNumElems)`** | `8`; `122`; `137` |
| `send_bytes` | `:agent_alltoall_ids`: `mpi.size × sizeof(Int64)`; `:agent_alltoallv_ids`: items × `sizeof(AgentID)`; `:agent_alltoallv_state`: items × `sizeof(eltype(sendbuf))` — **mortal: `Tuple{AgentID,Bool,T}`**, nicht `sizeof(T)` | `8×8`; `137·8 = 1096`; `122·sizeof(Tuple{AgentID,Bool,AgentA{128}})` |
| `recv_bytes` | wie `send_bytes` mit den recv-Counts | `…` |
| `items` | 0 | `0` |
| `kind` | `:agent_alltoall_ids`: `:alltoall` (MPI-Alltoall); `:agent_alltoallv_*`: `:alltoallv` (MPI-Alltoallv) | `:alltoallv` |

**Hook 10 — `edges_alltoall!` / `removeedges_alltoall!` (`MPI.jl` Z. 353 / 432), je Edge-Typ `ET`**

| field | value (description) | value example |
|---|---|---|
| `label` | `:edge_add_alltoall` / `:edge_add_alltoallv` bzw. `:edge_remove_alltoall` / `:edge_remove_alltoallv` — misst das **Pending-Volumen des aktuellen Transfers** (Verteilungs-Events entfernt, s. oben) | `:edge_add_alltoallv` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | Edge-Typ `ET` | `RandomConnection` |
| `start_ns` | absoluter Startzeitpunkt je Event | `124350000` |
| `duration_ns` | Wall-Time des jeweiligen Kollektivs | `:edge_add_alltoallv` `22000` |
| `send_items` | `:edge_*_alltoall`: `mpi.size` (Bufferlänge des Alltoall: ein Count pro PE); `:edge_*_alltoallv`: `length(sendbuf.data)` (Anzahl transfernder Kanten) | `8`; `841` |
| `recv_items` | `length(recvbuf.data)` | `790` |
| `send_bytes` | `:edge_*_alltoall`: `mpi.size × sizeof(Int64)`; `:edge_*_alltoallv`: `length(sendbuf.data) × sizeof(eltype(sendbuf.data))` — Storage-Typ, z. B. `Tuple{AgentID,CE}` (auch stateless Edge-Typen übertragen mindestens die Ziel-ID) | `64`; `841·sizeof(Tuple{AgentID,CE})` |
| `recv_bytes` | analog recv-Buffers | `…` |
| `items` | 0 (Verteilungs-Events entfernt) | `0` |
| `kind` | `:edge_*_alltoall`: `:alltoall` (MPI-Alltoall); `:edge_*_alltoallv`: `:alltoallv` (MPI-Alltoallv) | `:alltoallv` |

**Hook 11 — `join` (`MPI.jl` Z. 492, neue kwargs `sim`, `label`, `type`)**

`join(vec; sim = nothing, label = nothing, type = Nothing)` emittiert die beiden Mechanismus-Events `:join_sizes`/`:join_values` (type = `type`-Kwarg); bei `label ≠ nothing` zusätzlich einen Purpose-Event (`kind = phase`, Label = `label`, gleicher `type`) — **in `join` selbst**, der als Summary-Zeile die Gesamt-Join-Zeit liefert. Die Call-Sites übergeben nur kwargs, z. B. `join(aids; sim = sim, label = :join_died, type = T)`. Zweck-Lexikon: `:join_died` (`finish_write!`, type=T) · `:join_spatial_ids` / `:join_spatial_poss` / `:join_spatial_edges` (`ConnectSpatial`, type=`at`) · `:join_idmapping` (Init, Phase 2). `sim = nothing` → keine Events; `label = nothing` → Mechanismus-Events ohne Wrapper (User-Opt-in ohne Zweck).

| field | value (description) | value example |
|---|---|---|
| `label` | Purpose-Event (nur bei `label`-Kwarg): `:join_died`, `:join_spatial_ids`, … · Mechanismus-Events: `:join_sizes` (Alltoallv der Längen) / `:join_values` (Alltoallv der Werte), Children des Purpose-Events | `:join_spatial_poss` |
| `caller` | Transition-Funktion des `apply!` (User-Calls ohne `sim` bleiben uninstrumentiert) | `flock` |
| `context` | `:apply` (interne Call-Sites in `apply!`); `:init` für idmapping (Phase 2); User-Opt-in außerhalb: aktueller Context (`:none`) | `:apply` |
| `type` | `type`-Kwarg (identisch auf Purpose- und Mechanismus-Ebene; `Nothing`, wenn nicht übergeben) | `AgentA{128}` |
| `start_ns` | absoluter Startzeitpunkt je Event | `124460000` |
| `duration_ns` | Purpose-Event: Gesamt-Join-Zeit (Summary-Zeile); Mechanismus-Events: Wall-Time des jeweiligen Alltoallv | `:join_spatial_poss` `65000`; `:join_values` `60000` |
| `send_items` | `:join_sizes`: `mpi.size` (Bufferlänge des Alltoall: eine `Int32`-Länge pro PE); `:join_values`: `length(vec)`; Purpose-Events: 0 | `8`; `12500` |
| `recv_items` | `:join_sizes`: `mpi.size`; `:join_values`: `length(recv)`; Purpose-Events: 0 | `8`; `11800` |
| `send_bytes` | `:join_sizes`: `mpi.size × sizeof(Int32)`; `:join_values`: `length(vec) · sizeof(T)`; Purpose-Events: 0 | `32`; `12500·16` (SVector2f64-Poss) |
| `recv_bytes` | analog | `4`; `16` |
| `items` | 0 | `0` |
| `kind` | Mechanismus-Events: `:alltoallv` (MPI-Alltoallv); Purpose-Event: `:phase` | `:alltoallv` |

**Hook 12 — `finish_write!` (`AgentMethods.jl` Z. 303), je Agent-Typ `T`**

| field | value (description) | value example |
|---|---|---|
| `label` | `:allreduce_mustcopy` (**läuft immer**, 0 Bytes) · `:join_died` (nur mortal; via `label`-Kwarg an `join`, in `join` emittiert; Children `:join_sizes`/`:join_values`, s. Hook 11) · `:allreduce_networkchanged` · `:memcpy_state` · `:win_shmstate` (`Win_allocate_shared` + memcpy + `Win_fence` gebündelt) · `:win_shmdied` (mortal) | `:win_shmstate` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | Agent-Typ `T` | `AgentA{128}` |
| `start_ns` | absoluter Startzeitpunkt je Event | `124440000` |
| `duration_ns` | Wall-Time der jeweiligen Operation (`:memcpy_state` rein lokal, `:win_shmstate` inkl. Fence) | `:allreduce_mustcopy` `800`; `:win_shmstate` `9000` |
| `send_items` | `:allreduce_mustcopy`: 1 (Bool); `:allreduce_networkchanged`: `n_edge_types` (Vektor der Länge `length(sim.typeinfos.edges_types)`); `:join_died`: 0 (Volumen bei den Children) | `1` |
| `recv_items` | analog | `1` |
| `send_bytes` | `:allreduce_mustcopy`: `sizeof(Bool)`; `:allreduce_networkchanged`: `n_edge_types × sizeof(Bool)`; `:join_died`: 0 (Volumen bei den Children, s. Hook 11); `:memcpy_state`/`:win_shmstate`: 0 (lokal/Shared-Memory) | `1` |
| `recv_bytes` | analog | `0` |
| `items` | 0 | `0` |
| `kind` | `:allreduce_*`: `:allreduce` (MPI-Allreduce); `:join_died`/`:memcpy_state`: `:phase`; `:win_shmstate`/`:win_shmdied`: `:win_fence` (Shared-Memory-Fence) | `:win_fence` |

**Hook 13 — `prepare_spatial_neighbors!` (`ConnectSpatial.jl` Z. 434), je Agent-Typ `at`**

Hooks liegen **pro `at`** im `for at`-Loop: Rebuild-Branch (`if ! haskey(...) || snhash != hash(sn)`) → `:spatial_collect`/`:spatial_kdtree`; **Cache-Treffer → `:spatial_cached`** (type=`at`, kind=phase, Dauer ≈ 0, misst nur den `snhash`-Check-Pfad). Damit gibt es pro `at` und `apply!` genau ein Spatial-Marker-Event; die Cache-Hit-Rate ist direkt zählbar: `count(:spatial_cached) / (count(:spatial_cached) + count(:spatial_collect))`. Diese Events sind die Top-Level-Spatial-Events des Records (kein Wrapper).

| field | value (description) | value example |
|---|---|---|
| `label` | `:spatial_collect` (um `_get_ids_poss_states`; enthält bei `must_join` die Purpose-Events `:join_spatial_ids`/`_poss`/`_edges` mit `:join_sizes`/`:join_values`-Children, s. Hook 11) · `:spatial_kdtree` (um `_create_kdtree!`, nur bei `length(st) > 0`) · `:spatial_cached` (Cache-Treffer, `else`-Branch) | `:spatial_cached` |
| `caller` | Transition-Funktion | `flock` |
| `context` | `:apply` | `:apply` |
| `type` | Agent-Typ `at` aus `SpatialNeighbors.agenttypes` | `AgentA{128}` |
| `start_ns` | absoluter Startzeitpunkt je Event | `123660500` |
| `duration_ns` | Wall-Time der jeweiligen Rebuild-Teilarbeit; `:spatial_cached` ≈ 0 (nur `snhash`-Check) | `:spatial_collect` `6000`; `:spatial_kdtree` `48000`; `:spatial_cached` `200` |
| `send_items` / `recv_items` | 0 (lokal) | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | `:phase` (lokale Phase, kein Kollektiv) | `:phase` |

**Hook 14 — `mapreduce` (`AgentMethods.jl` Z. 536), Lazy-Record auch außerhalb von `apply!`**

`mapreduce` setzt den Context per `_inst_set_context!(sim, :mapreduce)` (Reset per `_inst_set_context!(sim, :none)`); `func` bleibt beim Default `:none` → `caller` = `nothing` (außerhalb von `apply!` ohnehin `nothing`).

| field | value (description) | value example |
|---|---|---|
| `label` | `:mapreduce` (Top-Level) mit Nested `:mapreduce_local` (lokale Schleife) + `:mapreduce_allreduce` | `:mapreduce` |
| `caller` | Transition-Funktion (außerhalb von `apply!`: `nothing`; Closures → `:anon_<datei>:<zeile>`, Fallback `:anonymous`) | `flock` |
| `context` | `:mapreduce` (wird von `mapreduce` gesetzt, nach Ende Reset auf `:none`) | `:mapreduce` |
| `type` | Agent-Typ `T` | `AgentA{128}` |
| `start_ns` | absoluter Startzeitpunkt je Event | `123810000` |
| `duration_ns` | `:mapreduce`: Wall-Time gesamt (enthält Children); `:mapreduce_local`: Schleife; `:mapreduce_allreduce`: Kollektiv | `:mapreduce_local` `150000`; `:mapreduce_allreduce` `6000` |
| `send_items` | `:mapreduce_allreduce`: 1 (Reduktionsergebnis); sonst 0 | `1` |
| `recv_items` | analog | `1` |
| `send_bytes` | `:mapreduce_allreduce`: `sizeof(T)` des Reduktionstyps; sonst 0 | `sizeof(Float64) = 8` |
| `recv_bytes` | analog | `8` |
| `items` | 0 | `0` |
| `kind` | `:mapreduce`/`:mapreduce_local`: `:phase`; `:mapreduce_allreduce`: `:allreduce` (MPI-Allreduce) | `:allreduce` (bei `:mapreduce_allreduce`) |

**Diagnostic-Events (nur `inst.diagnostic == true`)**

| field | value (description) | value example |
|---|---|---|
| `label` | `:ready_wait_<Kollektiv-Label>` — direkt vor `agent_alltoallv_state`, `edge_*_alltoallv`, `join_values` | `:ready_wait_agent_alltoallv_state` |
| `caller` | Transition-Funktion | `flock` |
| `context` | wie das Folge-Event (in `apply!`: `:apply`) | `:apply` |
| `type` | wie das Folge-Event | `AgentA{128}` |
| `start_ns` | absoluter Startzeitpunkt | `124339000` |
| `duration_ns` | Wartezeit zwischen Buffer-Bereitstellung und Kollektiv-Start (Skalierungs-Diagnose) | `42000` |
| `send_items` / `recv_items` | 0 | `0` |
| `send_bytes` / `recv_bytes` | 0 | `0` |
| `items` | 0 | `0` |
| `kind` | `:barrier` (MPI-Barrier/Synchronisation) | `:barrier` |
| `diag` (CSV) | `true` (einzige Events mit `true`) | `true` |

**Bewusst nicht instrumentiert:** `finish_simulation!` (einmalig), `distribute!`/`sendagents!`/`sendedges!`/Init-Bcasts (Phase 2), `mapreduce`-Randfälle außerhalb von `apply!` sind via Lazy-Record abgedeckt.

## 6. Summary & Save (Phase 2 — Design finalisiert 2026-10-08)

**Format:** **HDF5** in die bereits an die Simulation angebundene Datei
(`sim.h5file`), Gruppe `/instrumentation/`. `save_instrumentation!(sim)` hat
keinen Pfad-Parameter und erzeugt keine zweite Datei. Wenn die Gruppe
`/instrumentation/` bereits existiert, bricht die Funktion mit einer
Fehlermeldung ab; ein zweiter Save in dieselbe Simulation/Datei ist damit
bewusst nicht erlaubt.

Die Parallel-/Nicht-Parallel-Semantik bleibt exakt die der bestehenden Writer
`write_agents` und `write_edges`: Es wird das bestehende
`new_dset` + `calc_displace` + `dset[start:last]`-Muster verwendet. Bei aktivem
Parallel-HDF5 schreiben alle Ranks in gemeinsame globale Datasets. Bei MPI ohne
Parallel-HDF5 schreibt jeder Rank in seine von Vahana verwaltete Per-Rank-Datei;
seriell entsteht eine einzelne Datei. Es gibt keinen Rank-0-Gather und keine
neue Dateistrategie in der Instrumentierung.

Die Funktion ist kollektiv und darf nur an einem synchronisierten Punkt
aufgerufen werden. Alle Ranks müssen denselben Save-Aufruf durchführen. Ein
leerer Event-Stream auf einzelnen Ranks ist erlaubt und wird wie bei den
bestehenden HDF5-Writern über eine leere lokale Partition behandelt.

- **`instrumentation_summary(sim)`** (kollektiv):
  1. Label-Synchronisation via `join(sort(collect(labels)))` (alle Ranks müssen dasselbe Label-Set kennen)
  2. pro `(label, type)`: Allgather von `(count, total_ns, min_ns, max_ns, bytes, items)`
  3. Aggregation: `min/mean/max` der Summen über Ranks, `imbalance = max/mean`, Bonus `wait_ratio = Σ barrier_* / Σ apply_total`
  4. Rückgabe `Vector{NamedTuple{(:label,:type,:count,:min_ns,:mean_ns,:max_ns,:imbalance,:bytes)}}`; `print=true` → PrettyTables
  - Offene Frage: `acc` (PhaseStats im Instrumentation) vs. Stream-Scan (~100 ms bei 100k Events, einmalig → Scan reicht wohl)
- **`save_instrumentation!(sim)`** (kollektiv):
  - schreibt ausschließlich in `sim.h5file`; falls `sim.h5file === nothing`, wird wie bei den bestehenden `write_*`-Funktionen zunächst `create_h5file!(sim)` verwendet. Danach wird geprüft, dass `/instrumentation/` noch nicht existiert; bei einer vorhandenen Gruppe folgt eine Fehlermeldung statt eines Überschreibens
  - **columnar** unter `/instrumentation/`: 1 Feld = 1 Dataset, alle mit demselben Partitionsschema (`calc_displace` → identische globale Länge und Rank-Offsets je Dataset). Im Nicht-Parallel-Modus übernimmt `new_dset` die bestehende Vahana-Semantik und schreibt pro Rank in die jeweilige Datei
  - **Symbol-Felder → ID-Integer-Spalten + Dictionaries**: `caller_id, context_id, type_id, label_id, kind_id` → `Int32`; Dictionaries unter `/instrumentation/dicts/{caller,context,type,label,kind}`. Die IDs werden aus der globalen Vereinigung der auf allen Ranks vorkommenden Werte deterministisch vergeben, sodass derselbe Wert in einem Save auf allen Ranks dieselbe ID besitzt. `type` wird als `string(T)` repräsentiert, `Nothing` erhält einen eigenen Eintrag
  - Dictionary-Strings werden als fixed-width Strings mit `INSTRUMENTATION_DICT_STRING_WIDTH = 64` Bytes gespeichert (UTF-8, maximale Nutzlänge 64 Bytes). Die Breite ist für alle fünf Dictionaries und alle Ranks identisch. Im Vahana-Core sind die längsten statischen Instrumentierungsnamen derzeit `:ready_wait_edge_remove_alltoallv` mit 32 Zeichen und `transition_without_read_with_edge!` mit 34 Zeichen; 64 Bytes decken diese Namen sowie normale externe Caller, anonyme Datei-/Zeilenlabels und parametrisierte Typnamen mit ausreichender Reserve ab. `string(T)` und externe Caller-Namen sind für User-Code grundsätzlich nicht nach oben beschränkt: Überschreitungen führen zu einer Fehlermeldung und werden nicht abgeschnitten.
  - Spalten (alle partitioniert): `caller_id, context_id, type_id, label_id, kind_id` (Int32); `transition_nr, record` (Int64); `diag` (Bool); `start_ns, dur_ns, send_items, recv_items, send_bytes, recv_bytes, items, agent_min_ns, agent_max_ns, agent_sum_ns` (Int64); **`agent_sum_sq_hi, agent_sum_sq_lo` (je Int64 — 128-Bit als Hi/Lo-Split, s. unten)**
  - Sub-Structs `comm`/`agentstats` werden zu Datasets entpackt, `nothing` → 0 (s. §2)
  - **`record` und `diag` sind Write-time-abgeleitet** (kein `InstEvent`-Feld): Für jeden Rank wird der Stream zunächst stabil sortiert. Primäres Kriterium ist `start_ns`; bei gleichen Startzeiten wird zuerst die längere Dauer sortiert, anschließend die ursprüngliche Stream-Position als deterministischer Tie-Breaker verwendet. Die ursprüngliche Position ist nur temporär und wird nicht exportiert. Danach werden Nesting und Record-Grenzen aus den Top-Level-Events `:apply_total`/`:mapreduce` abgeleitet (s. 1.1/B2). `diag` wird aus dem `:ready_wait_`-Label-Präfix abgeleitet
  - **`Int128` nicht nativ in HDF5.jl** (verifiziert 2026-10-08: `HDF5.hdf5_type_id(Int128)` → `MethodError`). Deshalb `agent_sum_sq` als **zwei Int64-Datasets** (`hi` = hohe 64 Bit, `lo` = niedrige 64 Bit), mit exakt denselben `calc_displace`-Offsets. Split und Reassembly erfolgen über explizite Bitoperationen mit `UInt64`/`UInt128`; signierte Konversionen mit gesetztem Vorzeichenbit werden nicht implizit verwendet. Extremwerte einschließlich negativer Werte werden im Serialtest abgedeckt
  - **keine `empty!` danach**: Da ein zweiter Save wegen der bereits vorhandenen `/instrumentation/`-Gruppe ohnehin mit einer Fehlermeldung abbricht, bleibt der Stream nach einem erfolgreichen Save unverändert. Memory-Auswege bleiben manuell (`enable_instrumentation!(false)`, `empty!(sim.instrumentation.events)` oder neue Simulation), s. §8
  - Relative Phasen-Zeiten in der Auswertung: `event.start_ns − rec_t0` (rec_t0 = Start des `:apply_total`-Events des Records)
- **`load_instrumentation(path)`** — MPI-freies Laden für Nachanalyse (REPL): liest `sim.h5file` → eine `DataFrame` (IDs über die Diktions zurückgemappt, `agent_sum_sq` aus Hi/Lo reassembliert)
- **Plots** (externes Skript, `tools/` oder separates Pkg): gestapelter Balken pro Record (lokale Transition | spatial join | kdtree | Agent/Edge MPI | Barrier-Wartezeit | finish_write), Imbalance über PE-Zahl, Bytes/Alltoallv über PE-Zahl

**Test-Hinweis (2026-10-08):** Parallel-Pfad (partitionierte Datasets via `dxpl_mpio=:collective`) ist mechanisch identisch zu `write_agents`/`write_edges` und wird in `test/mpi/test_instrumentation.jl` auf einem funktionsfähigen MPI-Setup abgedeckt. Die lokale Dev-Umgebung (OpenMPI 5.0.10, root) kann aktuell `MPI_Init` nicht ausführen (`PMIU_write error; fd=-1` — reproduzierbar auch mit einem 2-Zeilen-Programm, d. h. MPI-umgebungsbedingt, nicht Int128-/Code-spezifisch) → Multi-Rank-Verifikation dort nicht möglich. Serial-Pfad + Int128-Hi/Lo-Split sind serial verifiziert (Split/Join-Roundtrip über alle Extremwerte inkl. `typemax`/Negative, HDF5-Write/Read serial grün). Zusätzlich abzudecken: vorhandene `/instrumentation/`-Gruppe → Fehlermeldung; leerer Event-Stream auf einem Rank; gleiche Dictionary-IDs bei Werten, die auf unterschiedlichen Ranks erstmals auftreten; feste Dictionary-Stringbreite inklusive Überschreitungsfehler; stabile Sortierung bei gleichen `start_ns` (inkl. Dauer- und Streampositions-Tie-Breaker); sowie der Nicht-Parallel-MPI-Pfad mit einer Datei pro Rank analog zu `write_agents`/`write_edges`.

## 7. Umsetzungsphasen

**Phase 1 — Kern (MVP):**
1. ✅ `src/Instrumentation.jl`: `InstEvent`, `Instrumentation`, `_inst_begin!/_inst_end!`, `_inst_set_context!`, `_inst_caller_label`, `_inst_diag_barrier`
2. ✅ `Vahana.jl`: `include` + Exports
3. ✅ `Simulation.jl`: Feld `instrumentation::Instrumentation` in `create_model` (1 Zeile, kein Default) + Initialisierung in `create_simulation` + Module-Level-Switch `enable_instrumentation!(Bool)`/`instrumentation_enabled()` (Default aus, 1.1/5.8 + Nachtrag 2026-10-06); Include-Reihenfolge: `Instrumentation.jl` vor `Simulation.jl`
4. ✅ Hooks in `apply!` (#1–8) + Per-Agent-Zeitstatistik in `transition_with_*!` (#5b, nur diagnostic) — inkl. Refactor (A): gemeinsamer `_inst_transition_call`-Helfer statt vier duplizierter Messblöcke
5. ✅ Hooks + Byte-Zähler in `MPI.jl` (#9, 10, 11 + `join`-kwargs `sim`/`label`/`type`, Purpose-Wrapper in `join`) + `label`/`type` an den `join`-Call-Sites (`finish_write!`, `ConnectSpatial`)
6. ✅ Sub-Phasen in `finish_write!` (#12) — `copy_shm!` (Copy-Pfad) bleibt bewusst nicht instrumentiert; `:memcpy_state` nur im `:independent`-Fall, `:win_shmstate` nur bei `must_copy_mem`, `:join_died`/`:allreduce_networkchanged`/`:win_shmdied` nur mortal
7. ✅ `prepare_spatial_neighbors!` (#13) — **Test-Fund (2026-10-07):** `finish_spatial_neighbors!` löscht `neighbors_infos` für alle Typen in `write` → Cache-Treffer (`:spatial_cached`) nur, wenn der Spatial-Typ in dem Step **nicht** geschrieben wird; `join` läuft nur bei `mpi.active` (Single-Process ohne MPIexec: keine `join_spatial_*`-Events → im MPI-Test abgedeckt)
8. ✅ `mapreduce` + Lazy-Record-Mechanik (#14) — nur der Agent-`mapreduce` (`AgentMethods.jl`) ist instrumentiert; der Edge-`mapreduce` (`EdgeMethods.jl`) bleibt außerhalb des Plan-Scope; `:mapreduce_allreduce` fehlt bei `$nompi` (kein Kollektiv)
9. ✅ Module-Level-Switch (per-Sim enable/disable/reset **entfernt**, s. Nachtrag 2026-10-06)
10. ✅ Tests: `test/instrumentation_smoke.jl` (off → keine Events; Event-/Label-Zählung; `transition_nr`-Invariante pro Record; Nesting/Stack-Balancing; alle vier `transition_*`-Varianten inkl. `:transition_stats`; Switch-Off nach World-Age; Off-Microbenchmark via `@elapsed` (gemessen: off ≈ 0 ns/call, on ≈ 48 ns/call bei 10k `_inst_phase`-Aufrufen); `code_llvm`-Check via `IOBuffer` (Julia ≥ 1.12: `@code_llvm`/`code_llvm` geben `nothing` zurück, schreiben in ein `IO` — Off-Pfad ist auf `ret i64 42` gefaltet, kein `time_ns`; An-Pfad enthält `time_ns`, ~27 KB LLVM = nicht pathologisch). `test/mpi/test_instrumentation.jl` (Multi-Rank: kollektives An/Aus-Toggle, per-Rank Event-Ströme, Invarianten, Cross-Rank-Eventcount-Gleichheit via `MPI.Allreduce`; grün mit n=2 und n=3). **Test-Fund (2026-10-07):** (a) der `prepare_write!`-Hook hat den 3-Argument-Dispatcher (`prepare_write!(sim, read, add_existing)` = `t -> prepare_write!(sim, read, t in add_existing, t)`) zunächst übersprungen → `prepare_write!` lief nie → `addexisting`-Test-Suite fiel; Fix: `T in addexisting` am Call-Site. (b) Vahana-Semantik (vorhanden, auch im Baseline-Commit): ein `with_edge`-`apply!` direkt nach einem `apply!` ohne `with_edge` prozessiert 0 Agenten (leeres edgeread-Buffer) → die vier `transition_*`-Varianten dürfen im Smoke-Test nicht auf einer Simulation verkettet werden (frische Sim pro Variante).

**Phase 2 — Summary/Save:**
11. `instrumentation_summary` (Allgather, imbalance)
12. `save_instrumentation!` (HDF5 in `sim.h5file`, bestehende Parallel-/Nicht-Parallel-Strategie, columnar + Symbol-Dictionaries mit festen Stringbreiten + Int128-Hi/Lo + stabile Sortierung, s. §6) + `load_instrumentation` (→ `DataFrame`)
13. `acc`/PhaseStats, falls Stream-Scan zu langsam wird
14. `distribute!`/`sendagents!`/`sendedges!`-Hooks (Init-Phase)

**Phase 3 — Auswertung:**
15. Auswertungsskript/Plots (Stacked Bar, Imbalance-over-PEs, Gantt)
16. optional: Perfetto/Chrome-Trace-Export

## 8. Risiken / offene Punkte

- **Generiertes Struct:** `create_model`-Änderung ist 1 Zeile, aber typverändernd → bestehende Test-Suite muss grünen; `@code_llvm`-Smoke-Test, dass der Off-Pfad (globaler Switch aus) leer gefaltet wird; Switch nach `@mayassert`-Vorbild (1.1/5.8 + Nachtrag 2026-10-06)
- **Communicator-Annahme (5.5):** alle instrumentierten Kollektive laufen über `COMM_WORLD`; Doku-Hinweis, `comm`-Feld erst bei neuen Domänen
- **Join-Abdeckung (5.7):** „instrumentierte interne Pfade“, nicht jeder Join; Phase-2-Inventur der Call-Sites
- **`join`-kwargs:** semi-breaking Signatur-Änderung (kwargs mit Defaults, ok); User-Modelle, die `join` selbst aufrufen, bleiben ohne `sim` uninstrumentiert, können aber per `sim` (+ optional `label`) opt-in (Doku-Hinweis)
- **Memory:** unbounded Event-Stream (~3 KB/apply!), und `reset_instrumentation!` ist entfernt (Nachtrag 2026-10-06). `save_instrumentation!` leert den Stream **nicht**; außerdem ist wegen der vorhandenen `/instrumentation/`-Gruppe kein zweiter Save in dieselbe Datei erlaubt → Auswege: manuell `empty!(sim.instrumentation.events)`, `enable_instrumentation!(false)` (wirkt erst nach World-Age) oder neue Simulation; zusätzlich dupliziert `copy_simulation` den Stream (bewusst, s. 1.1/5.8)
- **Diagnostic-Modus verfälscht Timing** — in Doku und in der Ausgabe kennzeichnen (Flag in Summary-Header)
- **`sizeof` bei mortal-Typen** (Tuple-Payload) — Call-Site-Logik, in Test abdecken
- **Per-Agent-Perzentile** (p99 etc.) sind mit der Momente-Statistik (min/max/sum/sum-sq, 5b) nicht abbildbar; Histogramm-Bins als optionale Ergänzung, falls die Momente-Auswertung unzureichend ist
- **diagnostic-Modus** misst jetzt zusätzlich Per-Agent-Zeiten (2× `time_ns`/Agent) — Doku-Hinweis: diagnostic ist umso stärker ein reiner Diagnosemodus, kein Benchmarkmodus
- **Switch-Wirkung:** der Module-Level-Switch wirkt erst nach World-Age-Barrier (wie `enable_asserts`) — Toggle in laufenden MPI-Runs kann zu gemischtem On/Off-Zustand zwischen Ranks führen, wenn nicht synchron getoggelt; Doku-Hinweis
- **`num_transitions`-Invariante (Nachtrag 2026-10-06):** `transition_nr` wird in `_inst_end!` aus `sim.num_transitions` gelesen; der Increment in `apply!` muss daher **nach** dem `_inst_end!(:apply_total)` stehen (**implementiert:** `_inst_end!(:apply_total)` + `_inst_set_context!(sim, :none)` stehen direkt vor `sim.num_transitions = sim.num_transitions + 1`). Verletzt die Invariante ein späterer Code-Pfad (Refactoring, neuer Long-Lived-Hook mit Increment im Intervall), verschiebt sich `transition_nr` still um 1 — in der Auswertung nur schwer erkennbar. Gegenmaßnahme: Unit-Test, der pro Record prüft, dass alle Events (inkl. `:apply_total`) dieselbe `transition_nr` tragen

## 9. Hypothesen, die die Instrumentierung testen soll (aus Report, übernommen)

1. **Globale Replikation:** `join`-Volumen wächst mit Gesamt-Agentenzahl; `spatial_kdtree` bleibt bei Strong Scaling pro Rank ≈ konstant (und: Cache-Treffer → `spatial_cached` ≈ 0 in vielen Steps)
2. **Barrier-Fixkosten:** zwei Barrieren pro `apply!` werden bei sinkender lokaler Arbeit relativ teurer
3. **Kollektive mit Null-Nutzlast:** Count-Austausch + Latenz bleiben, auch ohne Payload
4. **Shared-Memory-Verwaltung in `finish_write!`:** Allreduce + Win-Fence pro Step
5. **Imbalance-Diagnose:** `ready_wait` (diagnostic) hoch + Kollektiv klein ⇒ Lastungleichgewicht; `barrier_pre_apply`/`barrier_post_apply` groß ⇒ Imbalance in prepare/transmit
6. **Stochastische Transition-Varianz:** `agentstats.max_ns / mean ≫ 1` bzw. `std / mean ≫ 0` ⇒ einzelne Agenten desselben Typs sind deutlich teurer (stochastische Code-Zweige) → Lastverteilung nach Agenten-„Zeit“ statt -Anzahl wird relevant (`:transition_stats`, Hook 5b)

**Faustregeln:** `barrier_*` groß ⇒ Imbalance der Vorgängerphase · `agent_alltoallv_state`-Zeit groß bei kleinen Bytes ⇒ Latenz/Netz · groß bei großen Bytes ⇒ Volumen/Partitionierung · `finish_write`-Allreduce groß ⇒ Synchronisationsfixkosten · ΣWarten ≫ ΣTransfer ⇒ Limit ist Imbalance, nicht Bandbreite.

## 10. Current event inventory and NodeSharedCellList

This inventory follows `EventLabel` in `src/Instrumentation.jl` and
supersedes the historical spatial description in sections 5–7 for the
registered `geom_*` API. `ReplicatedKDTree` rebuilds every selected
snapshot; `spatial_cached` is retained for legacy traces and call sites.

### Initialization and distribution

- `distribute`
- `barrier_pre_distribute`
- `barrier_post_distribute`
- `raster_bcast`
- `agent_init_alltoall`
- `agent_init_alltoallv`
- `ready_wait_agent_init_alltoallv`
- `agent_alltoall_ids`
- `agent_alltoallv_ids`
- `ready_wait_agent_alltoallv_ids`
- `agent_alltoall_state`
- `agent_alltoallv_state`
- `ready_wait_agent_alltoallv_state`
- `edge_add_alltoall`
- `edge_add_alltoallv`
- `ready_wait_edge_add_alltoallv`
- `edge_remove_alltoall`
- `edge_remove_alltoallv`
- `ready_wait_edge_remove_alltoallv`

### Apply and legacy spatial phases

- `apply_total`
- `prepare_read`
- `prepare_write`
- `prepare_spatial`
- `barrier_pre_apply`
- `transition`
- `barrier_post_apply`
- `edges_add`
- `edges_remove`
- `finish_read`
- `finish_write`
- `finish_spatial`
- `memcpy_state`
- `win_shmstate`
- `win_shmdied`
- `spatial_collect`
- `spatial_kdtree`
- `spatial_cached`
- `allreduce_mustcopy`
- `allreduce_networkchanged`
- `sendagents`
- `sendedges`

### Mapreduce, joins and diagnostics

- `mapreduce`
- `mapreduce_local`
- `mapreduce_allreduce`
- `join_died`
- `join_sizes`
- `ready_wait_join_sizes`
- `join_values`
- `ready_wait_join_values`
- `join_idmapping_keys`
- `join_idmapping_values`
- `join_spatial_poss`
- `join_spatial_edges`
- `join_spatial_ids`
- `transition_stats`

### NodeSharedCellList events

All seven events have kind `phase` and are nested under `prepare_spatial`.
Window unlocking and freeing stay within the existing `finish_spatial`
event. Never add nested phase durations to their parent.

| Event | Measured work | Byte counters |
| --- | --- | --- |
| `cell_layout_select` | Adaptive choice and global live count (`:auto` only) | `Allgather` when active |
| `cell_collect_pack` | Local collection, cell keys, and owner packing | None |
| `cell_exchange` | Global redistribution to per-node owners | Sum of Counts, Headers and Records |
| `cell_index_plan` | Owner counts, size exchange and write ranges | Node-local `Allgather` |
| `cell_shared_alloc` | Shared buffer creation, local mapping and access epochs | None |
| `cell_index_fill` | Write this owner's share of the index | None |
| `cell_publish` | Window sync, node barrier, window sync | None |

Byte counters measure logical MPI payload, including self and same-node
traffic, not physical network traffic. Header and record send counts use
per-destination counts even when multiple destinations share one packed
range. There are no separate MPI sub-events or new MPI calls. Window
management, synchronization, and shared-memory writes do not report
payload bytes. Query time remains in `transition`.

### RandomNeighborhood events

Record one `prepare_random` interval per selected random neighborhood
and rank. Its `type` field identifies the candidate agent type. The four
child events are not added to the parent duration.

| Event | Kind | Measured work and counters |
| --- | --- | --- |
| `prepare_random` | `phase` | Complete sample preparation; no byte counters. |
| `random_before_request` | `phase` | Candidate mapping and count exchange, drawing, local results, request packing, request count exchange, and request buffer allocation. |
| `random_request_exchange` | `alltoallv` | Exchange remote candidate ordinals; record send and receive item counts and logical buffer bytes. |
| `random_reply_exchange` | `alltoallv` | Exchange neighbor IDs and optional projections; record send and receive item counts and logical buffer bytes. |
| `random_after_reply` | `phase` | Store replies at the original draw positions; `items` is the number of replies stored. |

Reply construction and reply buffer allocation are measured only by the
parent. Candidate and request count exchanges have no separate byte
counters, so the two exchange events do not describe the total traffic.
Logical buffer bytes are not measured network traffic. No additional MPI
calls are introduced. The dashboard exposes `prepare_random` in the phase
selector; its children are visible in the timeline and event table.

The HDF5 metadata version is 7. Only new label IDs are appended. Existing
IDs, event kinds, and the compound event layout are unchanged.
