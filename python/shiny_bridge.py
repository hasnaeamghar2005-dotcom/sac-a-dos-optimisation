"""Pont Python <-> R Shiny via `reticulate`.

Ce module expose des fonctions simples appelables directement depuis R
(`reticulate::source_python("python/shiny_bridge.py")`).
Il réutilise `python/algorithms.py` pour Programmation Dynamique, Force Brute (Méthodes Exactes)
et Glouton (Heuristique), et `python/metaheuristics.py` pour les 4 métaheuristiques binaires.
"""

from __future__ import annotations

from itertools import combinations
from pathlib import Path
import sys
from time import perf_counter
from typing import Any

_PROJECT_ROOT = Path(__file__).resolve().parent.parent
if str(_PROJECT_ROOT) not in sys.path:
    sys.path.insert(0, str(_PROJECT_ROOT))

from python.algorithms import (  # noqa: E402
    PreparedKnapsack,
    _greedy_plus_one_indices,
    prepare_problem,
    solve_brute_force_with_details,
    solve_dynamic_programming_with_details,
    solve_greedy_with_details,
)
from python.metaheuristics import (  # noqa: E402
    solve_binary_pso,
    solve_genetic_algorithm,
    solve_simulated_annealing,
    solve_tabu_search,
)
from python.repair import build_result_from_bits  # noqa: E402


SHINY_BRUTE_FORCE_MAX_ITEMS = 20
SHINY_BRUTE_FORCE_BUDGET = 300_000
SHINY_BRUTE_FORCE_LIMIT_NOTE = (
    "Limite atteinte (n > 20) — Recherche bornée à 300 000 itérations pour protéger R Shiny"
)

ALGORITHMS_CATALOG: list[dict[str, str]] = [
    {
        "key": "dynamic_programming",
        "label": "Programmation Dynamique",
        "category": "Méthode Exacte (Référence)",
        "complexity": "O(N × W)",
        "description": (
            "Référence optimale exacte (100 % optimal) via table 1D optimisée en O(N × W), "
            "avec bascule exacte Branch & Bound sur très grandes capacités."
        ),
    },
    {
        "key": "brute_force",
        "label": "Force Brute",
        "category": "Méthode Exacte",
        "complexity": "O(2^n)",
        "description": (
            "Méthode exacte alternative explorant les combinaisons 0/1 sur petites "
            "instances (sécurité activée si n > 20)."
        ),
    },
    {
        "key": "greedy",
        "label": "Glouton (Greedy)",
        "category": "Heuristique",
        "complexity": "O(n log n)",
        "description": (
            "Trie les objets par rapport valeur/poids (v_i / w_i) décroissant "
            "pour une solution rapide."
        ),
    },
    {
        "key": "simulated_annealing",
        "label": "Recuit Simulé",
        "category": "Métaheuristique",
        "complexity": "O(K · T_steps)",
        "description": (
            "Recherche locale probabiliste acceptant temporairement des dégradations "
            "selon exp(Δ/T) avec réparation gloutonne."
        ),
    },
    {
        "key": "tabu_search",
        "label": "Recherche Tabou",
        "category": "Métaheuristique",
        "complexity": "O(K · n)",
        "description": (
            "Explore tout le voisinage 1-flip en mémorisant les mouvements récents "
            "dans une liste tabou avec critère d'aspiration."
        ),
    },
    {
        "key": "genetic_algorithm",
        "label": "Algorithme Génétique",
        "category": "Métaheuristique",
        "complexity": "O(G · P · n)",
        "description": (
            "Fait évoluer une population de chromosomes 0/1 par tournoi, croisement, "
            "mutation et réparation gloutonne."
        ),
    },
    {
        "key": "binary_pso",
        "label": "Essaim de Particules (Binary PSO)",
        "category": "Métaheuristique",
        "complexity": "O(I · S · n)",
        "description": (
            "Fait évoluer des particules binaires via vitesse continue, fonction sigmoïde "
            "et réparation gloutonne."
        ),
    },
]

_CATALOG_BY_KEY = {entry["key"]: entry for entry in ALGORITHMS_CATALOG}


def _unwrap_scalar(value: Any, default: Any = None) -> Any:
    if isinstance(value, (list, tuple)):
        return value[0] if len(value) > 0 else default
    return value


def _to_float(value: Any, default: float = 0.0) -> float:
    raw = _unwrap_scalar(value, default)
    if raw is None:
        return default
    return float(raw)


def _to_int(value: Any, default: int = 0) -> int:
    raw = _unwrap_scalar(value, default)
    if raw is None:
        return default
    return int(round(float(raw)))


def normalize_items_from_r(items_input: Any) -> list[dict[str, Any]]:
    """Convertit un data.frame R (via reticulate), un dict de colonnes ou une liste en list[dict]."""
    if items_input is None:
        return []

    # Cas 1 : pandas.DataFrame (fréquent lorsque reticulate convertit un data.frame R)
    if hasattr(items_input, "to_dict") and callable(items_input.to_dict):
        records = items_input.to_dict(orient="records")
        return [
            {
                "nom": str(row.get("nom", row.get("Nom", f"Objet {idx + 1}"))),
                "poids": float(row.get("poids", row.get("Poids", 0.0))),
                "valeur": float(row.get("valeur", row.get("Valeur", 0.0))),
            }
            for idx, row in enumerate(records)
        ]

    # Cas 2 : dict orienté colonnes {"nom": [...], "poids": [...], "valeur": [...]}
    if isinstance(items_input, dict):
        noms = items_input.get("nom", items_input.get("Nom", []))
        poids = items_input.get("poids", items_input.get("Poids", []))
        valeurs = items_input.get("valeur", items_input.get("Valeur", []))
        if not isinstance(noms, (list, tuple)):
            noms = [noms]
        if not isinstance(poids, (list, tuple)):
            poids = [poids]
        if not isinstance(valeurs, (list, tuple)):
            valeurs = [valeurs]
        count = min(len(noms), len(poids), len(valeurs))
        return [
            {
                "nom": str(noms[idx]),
                "poids": float(poids[idx]),
                "valeur": float(valeurs[idx]),
            }
            for idx in range(count)
        ]

    # Cas 3 : déjà une list[dict]
    if isinstance(items_input, (list, tuple)):
        return [
            {
                "nom": str(row.get("nom", row.get("Nom", f"Objet {idx + 1}"))),
                "poids": float(row.get("poids", row.get("Poids", 0.0))),
                "valeur": float(row.get("valeur", row.get("Valeur", 0.0))),
            }
            for idx, row in enumerate(items_input)
            if isinstance(row, dict)
        ]

    raise TypeError("Format d'objets non reconnu depuis R/reticulate.")


def _enrich_selected_items(selected_items: list[dict[str, Any]]) -> list[dict[str, Any]]:
    enriched: list[dict[str, Any]] = []
    for item in selected_items:
        weight = float(item["poids"])
        value = float(item["valeur"])
        ratio = round(value / weight, 4) if weight > 0 else (None if value > 0 else 0.0)
        enriched.append(
            {
                "nom": str(item["nom"]),
                "poids": weight,
                "valeur": value,
                "ratio": ratio,
            }
        )
    return enriched


def _run_brute_force_shiny(
    items: list[dict[str, Any]],
    capacity: float,
    problem: PreparedKnapsack,
) -> dict[str, Any]:
    """Exécute Force Brute exacte pour n <= 20, ou bornée si n > 20 pour protéger R Shiny."""
    if problem.n <= SHINY_BRUTE_FORCE_MAX_ITEMS:
        selected, val, wt, ms, ops, status_note = solve_brute_force_with_details(
            items, capacity, prepared_problem=problem
        )
        return {
            "selected_items": selected,
            "total_value": val,
            "total_weight": wt,
            "exec_time_ms": round(ms, 4),
            "operations_count": int(ops),
            "status_note": status_note,
            "history": [],
        }

    # Sécurité spécifique R Shiny pour n > 20
    started = perf_counter()
    if problem.cap_int == 0:
        return build_result_from_bits(
            problem, [], (perf_counter() - started) * 1000.0, 1, [], None
        )

    g_val, g_wt, g_list, seed_ops = _greedy_plus_one_indices(
        problem.cap_int, problem.w_ints, problem.v_ints
    )
    best_val = g_val
    best_wt = g_wt
    best_indices: tuple[int, ...] = tuple(g_list)
    iterations = seed_ops
    budget_reached = False

    for size in range(1, problem.n + 1):
        for indices in combinations(range(problem.n), size):
            if iterations >= SHINY_BRUTE_FORCE_BUDGET:
                budget_reached = True
                break
            iterations += 1
            wt = sum(problem.w_ints[i] for i in indices)
            if wt <= problem.cap_int:
                val = sum(problem.v_ints[i] for i in indices)
                if val > best_val or (
                    val == best_val
                    and (wt < best_wt or (wt == best_wt and indices < best_indices))
                ):
                    best_val = val
                    best_wt = wt
                    best_indices = indices
        if budget_reached:
            break

    best_bits = [0] * problem.n
    for idx in best_indices:
        best_bits[idx] = 1

    elapsed_ms = (perf_counter() - started) * 1000.0
    note = SHINY_BRUTE_FORCE_LIMIT_NOTE if budget_reached else None
    return build_result_from_bits(
        problem, best_bits, elapsed_ms, iterations, [], note
    )


def get_algorithms_catalog() -> list[dict[str, str]]:
    """Retourne le catalogue officiel des 6 méthodes (Méthode Exacte, Heuristique, Métaheuristiques)."""
    return [dict(entry) for entry in ALGORITHMS_CATALOG]


def run_algorithm(
    items_input: Any,
    capacity: float,
    algorithm_key: str,
    params: dict[str, Any] | None = None,
    *,
    prepared_problem: PreparedKnapsack | None = None,
) -> dict[str, Any]:
    """Exécute un des 6 algorithmes et retourne un dictionnaire exploitable par R."""
    key = str(_unwrap_scalar(algorithm_key, "")).strip().lower()
    if key not in _CATALOG_BY_KEY:
        raise ValueError(
            f"Algorithme inconnu : '{algorithm_key}'. Choix valides : {list(_CATALOG_BY_KEY)}"
        )

    meta = _CATALOG_BY_KEY[key]
    cap = _to_float(capacity, 0.0)
    if prepared_problem is None:
        items = normalize_items_from_r(items_input)
        problem = prepare_problem(items, cap)
    else:
        items = items_input
        problem = prepared_problem
    cfg = params if isinstance(params, dict) else {}
    seed = _to_int(cfg.get("seed", 42), 42)

    if key == "dynamic_programming":
        selected, val, wt, ms, ops, status_note = solve_dynamic_programming_with_details(
            items, cap, prepared_problem=problem
        )
        raw = {
            "selected_items": selected,
            "total_value": val,
            "total_weight": wt,
            "exec_time_ms": round(ms, 4),
            "operations_count": int(ops),
            "status_note": status_note,
            "history": [],
        }
    elif key == "brute_force":
        raw = _run_brute_force_shiny(items, cap, problem)
    elif key == "greedy":
        selected, val, wt, ms, ops, status_note = solve_greedy_with_details(
            items, cap, prepared_problem=problem
        )
        raw = {
            "selected_items": selected,
            "total_value": val,
            "total_weight": wt,
            "exec_time_ms": round(ms, 4),
            "operations_count": int(ops),
            "status_note": status_note,
            "history": [],
        }
    elif key == "simulated_annealing":
        raw = solve_simulated_annealing(
            items,
            cap,
            initial_temp=_to_float(cfg.get("sa_initial_temp", 100.0), 100.0),
            cooling_rate=_to_float(cfg.get("sa_cooling_rate", 0.92), 0.92),
            min_temp=_to_float(cfg.get("sa_min_temp", 0.1), 0.1),
            iterations_per_temp=_to_int(cfg.get("sa_iters_per_temp", 20), 20),
            seed=seed,
            prepared_problem=problem,
        )
    elif key == "tabu_search":
        raw = solve_tabu_search(
            items,
            cap,
            max_iterations=_to_int(cfg.get("tabu_iterations", 120), 120),
            tabu_tenure=_to_int(cfg.get("tabu_tenure", 7), 7),
            seed=seed,
            prepared_problem=problem,
        )
    elif key == "genetic_algorithm":
        raw = solve_genetic_algorithm(
            items,
            cap,
            population_size=_to_int(cfg.get("ga_pop_size", 40), 40),
            generations=_to_int(cfg.get("ga_generations", 50), 50),
            crossover_rate=_to_float(cfg.get("ga_crossover_rate", 0.8), 0.8),
            mutation_rate=_to_float(cfg.get("ga_mutation_rate", 0.05), 0.05),
            seed=seed,
            prepared_problem=problem,
        )
    else:  # binary_pso
        raw = solve_binary_pso(
            items,
            cap,
            swarm_size=_to_int(cfg.get("pso_swarm_size", 30), 30),
            iterations=_to_int(cfg.get("pso_iterations", 50), 50),
            inertia=_to_float(cfg.get("pso_inertia", 0.7), 0.7),
            c1=_to_float(cfg.get("pso_c1", 1.5), 1.5),
            c2=_to_float(cfg.get("pso_c2", 1.5), 1.5),
            seed=seed,
            prepared_problem=problem,
        )

    total_weight = float(raw["total_weight"])
    fill_rate = round((total_weight / cap) * 100.0, 2) if cap > 0 else 0.0

    return {
        "algorithm": key,
        "algorithm_label": meta["label"],
        "category": meta["category"],
        "capacity": cap,
        "selected_items": _enrich_selected_items(raw["selected_items"]),
        "selected_count": len(raw["selected_items"]),
        "total_value": float(raw["total_value"]),
        "total_weight": total_weight,
        "fill_rate": fill_rate,
        "exec_time_ms": float(raw["exec_time_ms"]),
        "operations_count": int(raw["operations_count"]),
        "status_note": raw["status_note"] or "",
        "history": raw["history"],
    }


def compare_all_algorithms(
    items_input: Any,
    capacity: float,
    params: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Exécute les 6 algorithmes et calcule l'écart par rapport à la Force Brute (Méthode Exacte)."""
    items = normalize_items_from_r(items_input)
    cap = _to_float(capacity, 0.0)
    prepared_problem = prepare_problem(items, cap)

    results: list[dict[str, Any]] = []
    histories: list[dict[str, Any]] = []

    for entry in ALGORITHMS_CATALOG:
        res = run_algorithm(
            items,
            cap,
            entry["key"],
            params=params,
            prepared_problem=prepared_problem,
        )
        results.append(res)
        for point in res["history"]:
            histories.append(
                {
                    "algorithm": res["algorithm"],
                    "algorithm_label": res["algorithm_label"],
                    "iteration": int(point["iteration"]),
                    "best_value": float(point["best_value"]),
                }
            )

    dp_entry = next(r for r in results if r["algorithm"] == "dynamic_programming")
    reference_value = float(dp_entry["total_value"])

    summary_rows: list[dict[str, Any]] = []
    for res in results:
        val = float(res["total_value"])
        if reference_value > 0:
            optimality_rate = round((val / reference_value) * 100.0, 2)
            gap_pct = round(((reference_value - val) / reference_value) * 100.0, 2)
        else:
            optimality_rate = 100.0
            gap_pct = 0.0
        summary_rows.append(
            {
                "algorithm": res["algorithm"],
                "algorithm_label": res["algorithm_label"],
                "category": res["category"],
                "total_value": val,
                "total_weight": float(res["total_weight"]),
                "fill_rate": float(res["fill_rate"]),
                "selected_count": int(res["selected_count"]),
                "exec_time_ms": float(res["exec_time_ms"]),
                "operations_count": int(res["operations_count"]),
                "optimality_rate_pct": optimality_rate,
                "gap_vs_exact_pct": gap_pct,
                "is_reference_exact": res["algorithm"] == "dynamic_programming",
                "matches_best": abs(val - reference_value) < 1e-9,
                "status_note": res["status_note"],
            }
        )

    return {
        "capacity": cap,
        "item_count": len(items),
        "reference_algorithm": "dynamic_programming",
        "reference_value": reference_value,
        "best_value": reference_value,
        "results": summary_rows,
        "histories": histories,
    }
