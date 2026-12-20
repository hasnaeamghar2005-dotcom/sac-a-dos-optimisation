"""Suite de validation des 7 critères pour le projet Sac à Dos 0/1 (Python & R Shiny).

Exécution avec pytest :
    python -m pytest tests/test_validation_7_criteres.py -v

Exécution complète avec bilan formaté (inclut verify_shiny_python_sync.R) :
    python tests/test_validation_7_criteres.py
"""

from __future__ import annotations

from collections import Counter
import math
from pathlib import Path
import random
import shutil
import subprocess
import sys

PROJECT_ROOT = Path(__file__).resolve().parent.parent
if str(PROJECT_ROOT) not in sys.path:
    sys.path.insert(0, str(PROJECT_ROOT))

from python.shiny_bridge import (  # noqa: E402
    ALGORITHMS_CATALOG,
    compare_all_algorithms,
    run_algorithm,
)

ALL_ALGO_KEYS = [entry["key"] for entry in ALGORITHMS_CATALOG]
METAHEURISTIC_KEYS = [
    "simulated_annealing",
    "tabu_search",
    "genetic_algorithm",
    "binary_pso",
]

# Jeux de données de validation (avec noms uniques pour vérifier x_i in {0, 1})
MANUAL_EXAMPLE = (
    "Exemple manuel (W=5, opt=7)",
    [
        {"nom": "Obj_1", "poids": 2, "valeur": 3},
        {"nom": "Obj_2", "poids": 3, "valeur": 4},
        {"nom": "Obj_3", "poids": 4, "valeur": 5},
        {"nom": "Obj_4", "poids": 5, "valeur": 6},
    ],
    5.0,
)

DEFAULT_INSTANCE = (
    "Instance par défaut Shiny (6 objets, W=15)",
    [
        {"nom": "Livre", "poids": 2, "valeur": 6},
        {"nom": "Ordinateur", "poids": 5, "valeur": 10},
        {"nom": "Appareil photo", "poids": 3, "valeur": 8},
        {"nom": "Bouteille d'eau", "poids": 2, "valeur": 4},
        {"nom": "Veste", "poids": 4, "valeur": 7},
        {"nom": "Trousse de secours", "poids": 1, "valeur": 5},
    ],
    15.0,
)

DECIMAL_INSTANCE = (
    "Instance décimale (12 objets, W=18.5)",
    [
        {"nom": f"Dec_{i + 1}", "poids": round(1.25 + (i * 0.75) % 6.5, 2), "valeur": 10 + i * 7}
        for i in range(12)
    ],
    18.5,
)

GREEDY_TRAP_INSTANCE = (
    "Instance piège glouton (6 objets, W=10)",
    [
        {"nom": "Piege_Petit_Ratio", "poids": 1, "valeur": 2},
        {"nom": "Gros_Optimal_A", "poids": 5, "valeur": 9},
        {"nom": "Gros_Optimal_B", "poids": 5, "valeur": 9},
        {"nom": "Moyen_1", "poids": 4, "valeur": 6},
        {"nom": "Moyen_2", "poids": 3, "valeur": 4},
        {"nom": "Lourd_Inefficace", "poids": 9, "valeur": 11},
    ],
    10.0,
)


def _generate_random_instance(seed: int, n: int, cap_ratio: float = 0.45):
    rng = random.Random(seed)
    items = [
        {
            "nom": f"Item_{seed}_{i + 1}",
            "poids": rng.randint(1, 20),
            "valeur": rng.randint(5, 80),
        }
        for i in range(n)
    ]
    cap = float(max(5, int(sum(it["poids"] for it in items) * cap_ratio)))
    return f"Aléatoire n={n} (seed={seed})", items, cap


BENCHMARK_INSTANCES = [
    MANUAL_EXAMPLE,
    DEFAULT_INSTANCE,
    DECIMAL_INSTANCE,
    GREEDY_TRAP_INSTANCE,
    _generate_random_instance(101, 14),
    _generate_random_instance(202, 18),
]


def test_critere_1_respect_capacite():
    """Critère 1 : sum(w_i * x_i) <= W strictement respectée pour les 7 méthodes."""
    instances = BENCHMARK_INSTANCES + [_generate_random_instance(303, 25)]
    for label, items, cap in instances:
        for algo in ALL_ALGO_KEYS:
            res = run_algorithm(items, cap, algo)
            computed_wt = sum(float(it["poids"]) for it in res["selected_items"])
            assert res["total_weight"] <= cap + 1e-9, (
                f"[{label} | {algo}] total_weight={res['total_weight']} > W={cap}"
            )
            assert abs(computed_wt - res["total_weight"]) <= 1e-6, (
                f"[{label} | {algo}] Écart poids recalculé ({computed_wt}) vs retourné ({res['total_weight']})"
            )


def test_critere_2_unicite_objets():
    """Critère 2 : chaque objet sélectionné au maximum 1 fois (x_i dans {0, 1}, zéro doublon)."""
    for label, items, cap in BENCHMARK_INSTANCES:
        input_counts = Counter((it["nom"], float(it["poids"]), float(it["valeur"])) for it in items)
        for algo in ALL_ALGO_KEYS:
            res = run_algorithm(items, cap, algo)
            selected = res["selected_items"]
            assert len(selected) <= len(items), f"[{label} | {algo}] Plus d'objets sélectionnés que d'entrées"

            sel_names = [it["nom"] for it in selected]
            assert len(sel_names) == len(set(sel_names)), (
                f"[{label} | {algo}] Doublon détecté dans selected_items : {sel_names}"
            )

            for it in selected:
                key = (it["nom"], float(it["poids"]), float(it["valeur"]))
                assert input_counts[key] >= 1, f"[{label} | {algo}] Objet inconnu retourné : {it}"


def test_critere_3_optimalite_dp():
    """Critère 3 : DP == Force Brute sur instances exactes et aucune méthode ne dépasse DP."""
    for label, items, cap in BENCHMARK_INSTANCES:
        assert len(items) <= 20, "Les instances de comparaison exacte doivent avoir n <= 20"
        comp = compare_all_algorithms(items, cap)
        by_algo = {r["algorithm"]: r for r in comp["results"]}

        dp_val = by_algo["dynamic_programming"]["total_value"]
        bf_val = by_algo["brute_force"]["total_value"]
        assert abs(dp_val - bf_val) <= 1e-9, (
            f"[{label}] DP ({dp_val}) != Force Brute ({bf_val})"
        )

        for algo, row in by_algo.items():
            assert row["total_value"] <= dp_val + 1e-9, (
                f"[{label} | {algo}] valeur ({row['total_value']}) > optimum DP ({dp_val})"
            )


def test_critere_4_calcul_manuel():
    """Critère 4 : Vérification exacte sur l'exemple manuel (w=[2,3,4,5], v=[3,4,5,6], W=5 => opt=7)."""
    _, items, cap = MANUAL_EXAMPLE
    dp_res = run_algorithm(items, cap, "dynamic_programming")
    bf_res = run_algorithm(items, cap, "brute_force")

    assert dp_res["total_value"] == 7.0, f"DP attendu=7, obtenu={dp_res['total_value']}"
    assert bf_res["total_value"] == 7.0, f"Force Brute attendu=7, obtenu={bf_res['total_value']}"
    assert dp_res["total_weight"] <= 5.0
    assert bf_res["total_weight"] <= 5.0
    assert {it["nom"] for it in dp_res["selected_items"]} == {"Obj_1", "Obj_2"}
    assert {it["nom"] for it in bf_res["selected_items"]} == {"Obj_1", "Obj_2"}


def test_critere_5_temps_execution():
    """Critère 5 : Chaque algorithme retourne un temps d'exécution valide, numérique et > 0."""
    for label, items, cap in [MANUAL_EXAMPLE, DEFAULT_INSTANCE, DECIMAL_INSTANCE]:
        for algo in ALL_ALGO_KEYS:
            res = run_algorithm(items, cap, algo)
            t = res["exec_time_ms"]
            assert isinstance(t, (int, float)) and not isinstance(t, bool), (
                f"[{label} | {algo}] exec_time_ms non numérique : {t!r}"
            )
            assert math.isfinite(t) and t > 0.0, (
                f"[{label} | {algo}] exec_time_ms invalide ou non strictement positif : {t!r}"
            )


def test_critere_6_multi_seeds_metaheuristiques():
    """Critère 6 : 6 exécutions par métaheuristique avec graines différentes -> validité et stabilité."""
    seeds = [1, 7, 42, 123, 999, 2026]
    for label, items, cap in [DEFAULT_INSTANCE, DECIMAL_INSTANCE, GREEDY_TRAP_INSTANCE]:
        dp_opt = run_algorithm(items, cap, "dynamic_programming")["total_value"]
        for algo in METAHEURISTIC_KEYS:
            values = []
            for seed in seeds:
                res = run_algorithm(items, cap, algo, params={"seed": seed})
                assert res["total_weight"] <= cap + 1e-9, (
                    f"[{label} | {algo} | seed={seed}] dépassement capacité"
                )
                assert res["total_value"] <= dp_opt + 1e-9, (
                    f"[{label} | {algo} | seed={seed}] valeur > optimum DP"
                )
                assert res["exec_time_ms"] > 0.0
                assert len({it["nom"] for it in res["selected_items"]}) == len(res["selected_items"])
                values.append(res["total_value"])
            # Chaque exécution sur ces instances doit rester cohérente (>= 70% de l'optimal DP)
            min_ratio = min(values) / dp_opt if dp_opt > 0 else 1.0
            assert min_ratio >= 0.70, (
                f"[{label} | {algo}] instabilité détectée : values={values}, dp_opt={dp_opt}"
            )


def _find_rscript() -> str | None:
    which_r = shutil.which("Rscript")
    if which_r:
        return which_r
    candidates = sorted(
        Path("C:/Program Files/R").glob("R-*/bin/Rscript.exe"),
        reverse=True,
    )
    for cand in candidates:
        if cand.exists():
            return str(cand)
    return None


def main() -> int:
    criteria_checks = [
        ("1. Respect strict de la capacité maximale (sum w_i x_i <= W)", test_critere_1_respect_capacite),
        ("2. Unicité des objets sélectionnés (Sac à dos 0/1 sans doublon)", test_critere_2_unicite_objets),
        ("3. Optimalité de la Programmation Dynamique (DP == Force Brute, max global)", test_critere_3_optimalite_dp),
        ("4. Cohérence avec le calcul manuel (w=[2,3,4,5], v=[3,4,5,6], W=5 => opt=7)", test_critere_4_calcul_manuel),
        ("5. Mesure valide et strictement positive des temps d'exécution (time_ms > 0)", test_critere_5_temps_execution),
        ("6. Exécutions multiples (6 seeds) des 4 métaheuristiques valides et stables", test_critere_6_multi_seeds_metaheuristiques),
    ]

    passed_count = 0
    results_lines: list[str] = []

    for label, fn in criteria_checks:
        try:
            fn()
            passed_count += 1
            results_lines.append(f"[x] {label}")
        except Exception as exc:  # pragma: no cover
            results_lines.append(f"[ ] {label} -> ECHEC : {exc}")

    rscript = _find_rscript()
    r_sync_script = PROJECT_ROOT / "tests" / "verify_shiny_python_sync.R"
    crit7_label = "7. Cohérence stricte R Shiny / Python (reticulate)"
    if rscript and r_sync_script.exists():
        proc = subprocess.run(
            [rscript, str(r_sync_script)],
            cwd=str(PROJECT_ROOT),
            capture_output=True,
            text=True,
        )
        if proc.returncode == 0 and "[x] 7." in proc.stdout:
            passed_count += 1
            results_lines.append(f"[x] {crit7_label}")
        else:
            detail = (proc.stderr or proc.stdout).strip().splitlines()[-1:] or ["erreur inconnue"]
            results_lines.append(f"[ ] {crit7_label} -> ECHEC : {detail[0]}")
    else:
        results_lines.append(f"[ ] {crit7_label} -> Rscript introuvable")

    print("\n" + "=" * 72)
    print("BILAN DE VALIDATION AUTOMATISEE — SAC A DOS 0/1")
    print("=" * 72)
    for line in results_lines:
        print(line)
    print("-" * 72)
    print(f"Tests validés : {passed_count}/7")
    print("=" * 72)
    return 0 if passed_count == 7 else 1


if __name__ == "__main__":
    raise SystemExit(main())
