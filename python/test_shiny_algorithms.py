"""Suite de tests (pytest & unittest) vérifiant les invariants mathématiques des 7 algorithmes."""

from __future__ import annotations

import csv
from decimal import Decimal
from pathlib import Path
import random
import tempfile
import unittest
from unittest.mock import patch

from python.metaheuristics import (
    _tabu_iteration_budget,
    solve_binary_pso,
    solve_genetic_algorithm,
    solve_simulated_annealing,
    solve_tabu_search,
)
from python.repair import prepare_problem, repair_solution
from python.shiny_bridge import (
    SHINY_BRUTE_FORCE_LIMIT_NOTE,
    compare_all_algorithms,
    get_algorithms_catalog,
    run_algorithm,
)


DEFAULT_ITEMS = [
    {"nom": "Livre", "poids": 2.0, "valeur": 6.0},
    {"nom": "Ordinateur", "poids": 5.0, "valeur": 10.0},
    {"nom": "Appareil photo", "poids": 3.0, "valeur": 8.0},
    {"nom": "Bouteille d'eau", "poids": 2.0, "valeur": 4.0},
    {"nom": "Veste", "poids": 4.0, "valeur": 7.0},
    {"nom": "Trousse de secours", "poids": 1.0, "valeur": 5.0},
]

ALL_KEYS = (
    "dynamic_programming",
    "brute_force",
    "greedy",
    "simulated_annealing",
    "tabu_search",
    "genetic_algorithm",
    "binary_pso",
)


def _assert_solution_invariants(
    test_case: unittest.TestCase,
    result: dict,
    capacity: float,
    optimal_value: float,
) -> None:
    """Vérifie les invariants mathématiques sur une solution individuelle."""
    sel = result["selected_items"]
    calc_weight = float(
        sum((Decimal(str(it["poids"])) for it in sel), Decimal(0))
    )
    calc_value = float(
        sum((Decimal(str(it["valeur"])) for it in sel), Decimal(0))
    )
    test_case.assertAlmostEqual(result["total_weight"], calc_weight, places=6)
    test_case.assertAlmostEqual(result["total_value"], calc_value, places=6)
    test_case.assertLessEqual(result["total_weight"], capacity + 1e-9)
    test_case.assertLessEqual(calc_weight, capacity + 1e-9)
    test_case.assertLessEqual(result["total_value"], optimal_value + 1e-9)


class ShinyPythonAlgorithmsTests(unittest.TestCase):
    def test_catalog_has_7_official_algorithms_with_dp_reference(self) -> None:
        catalog = get_algorithms_catalog()
        self.assertEqual(len(catalog), 7)
        by_key = {entry["key"]: entry for entry in catalog}
        self.assertEqual(
            by_key["dynamic_programming"]["category"], "Méthode Exacte (Référence)"
        )
        self.assertEqual(by_key["brute_force"]["category"], "Méthode Exacte")
        self.assertEqual(by_key["greedy"]["category"], "Heuristique")
        for key in (
            "simulated_annealing",
            "tabu_search",
            "genetic_algorithm",
            "binary_pso",
        ):
            self.assertEqual(by_key[key]["category"], "Métaheuristique")

    def test_comparison_prepares_problem_once_for_all_algorithms(self) -> None:
        with patch(
            "python.shiny_bridge.prepare_problem", wraps=prepare_problem
        ) as comparison_prepare:
            with patch(
                "python.algorithms.prepare_problem", wraps=prepare_problem
            ) as algorithm_prepare:
                with patch(
                    "python.metaheuristics.prepare_problem", wraps=prepare_problem
                ) as metaheuristics_prepare:
                    comp = compare_all_algorithms(DEFAULT_ITEMS, 15.0)

        self.assertEqual(comparison_prepare.call_count, 1)
        self.assertEqual(algorithm_prepare.call_count, 0)
        self.assertEqual(metaheuristics_prepare.call_count, 0)
        self.assertEqual(len(comp["results"]), 7)

    def test_tabu_iteration_budget_scales_with_instance_size(self) -> None:
        self.assertEqual(_tabu_iteration_budget(100, 120), 120)
        self.assertEqual(_tabu_iteration_budget(1200, 120), 4)
        self.assertEqual(_tabu_iteration_budget(3000, 120), 1)
        self.assertEqual(_tabu_iteration_budget(1200, 2), 2)

    def test_greedy_repair_fixes_overloaded_vector_and_drops_lowest_ratio_first(self) -> None:
        items = [
            {"nom": "Rentable", "poids": 5.0, "valeur": 20.0},
            {"nom": "Moyen", "poids": 5.0, "valeur": 10.0},
            {"nom": "Mauvais", "poids": 5.0, "valeur": 5.0},
        ]
        problem = prepare_problem(items, capacity=10.0)
        repaired, _, wt = repair_solution([1, 1, 1], problem, fill_remaining=True)
        self.assertLessEqual(wt, problem.cap_int)
        self.assertEqual(repaired, [1, 1, 0])

    def test_dp_reference_matches_brute_force_and_bounds_all_methods_on_random_instances(
        self,
    ) -> None:
        rng = random.Random(2026)
        for trial in range(10):
            n = rng.randint(5, 14)
            is_decimal = trial % 2 == 1
            items = [
                {
                    "nom": f"Obj_{trial}_{i}",
                    "poids": round(rng.uniform(0.5, 12.5), 2)
                    if is_decimal
                    else float(rng.randint(1, 15)),
                    "valeur": round(rng.uniform(1.0, 45.0), 2)
                    if is_decimal
                    else float(rng.randint(2, 60)),
                }
                for i in range(n)
            ]
            capacity = (
                round(rng.uniform(8.0, 40.0), 2)
                if is_decimal
                else float(rng.randint(8, 40))
            )

            comp = compare_all_algorithms(items, capacity, params={"seed": 42})
            self.assertEqual(comp["reference_algorithm"], "dynamic_programming")
            by_algo = {row["algorithm"]: row for row in comp["results"]}

            dp_row = by_algo["dynamic_programming"]
            bf_row = by_algo["brute_force"]

            # Exactitude DP == Force Brute sur N <= 20
            self.assertAlmostEqual(dp_row["total_value"], bf_row["total_value"], places=6)
            self.assertAlmostEqual(dp_row["total_weight"], bf_row["total_weight"], places=6)
            self.assertEqual(dp_row["gap_vs_exact_pct"], 0.0)
            self.assertEqual(dp_row["optimality_rate_pct"], 100.0)
            self.assertTrue(dp_row["is_reference_exact"])

            # Aucune méthode ne dépasse W ni la valeur optimale DP
            for key in ALL_KEYS:
                row = by_algo[key]
                self.assertLessEqual(row["total_weight"], capacity + 1e-9)
                self.assertLessEqual(row["total_value"], dp_row["total_value"] + 1e-9)
                self.assertGreaterEqual(row["gap_vs_exact_pct"], 0.0)

                single = run_algorithm(items, capacity, key, params={"seed": 42})
                _assert_solution_invariants(self, single, capacity, dp_row["total_value"])

    def test_all_7_algorithms_reproducible_on_default_dataset(self) -> None:
        capacity = 15.0
        comp1 = compare_all_algorithms(DEFAULT_ITEMS, capacity, params={"seed": 42})
        comp2 = compare_all_algorithms(DEFAULT_ITEMS, capacity, params={"seed": 42})

        self.assertEqual(len(comp1["results"]), 7)
        self.assertEqual(comp1["reference_algorithm"], "dynamic_programming")
        self.assertEqual(comp1["reference_value"], 36.0)

        for row1, row2 in zip(comp1["results"], comp2["results"]):
            self.assertEqual(row1["algorithm"], row2["algorithm"])
            self.assertEqual(row1["total_value"], row2["total_value"])
            self.assertEqual(row1["total_weight"], row2["total_weight"])
            self.assertEqual(row1["operations_count"], row2["operations_count"])
            self.assertLessEqual(row1["total_weight"], capacity + 1e-9)
            self.assertLessEqual(row1["total_value"], 36.0 + 1e-9)

    def test_csv_datasets_comma_and_semicolon_invariants(self) -> None:
        csv_payloads = [
            (
                ",",
                [
                    ["nom", "poids", "valeur"],
                    ["Serveur", "8.5", "45.0"],
                    ["Switch", "3.0", "18.0"],
                    ["Onduleur", "10.0", "40.0"],
                    ["Routeur", "2.5", "16.0"],
                    ["Cables", "1.5", "9.0"],
                    ["NAS", "6.0", "32.0"],
                    ["Ecran", "4.0", "14.0"],
                ],
                15.0,
            ),
            (
                ";",
                [
                    ["Nom", "Poids", "Valeur"],
                    ["Lot A", "12", "55"],
                    ["Lot B", "7", "34"],
                    ["Lot C", "5", "24"],
                    ["Lot D", "9", "41"],
                    ["Lot E", "3", "15"],
                    ["Lot F", "11", "48"],
                ],
                20.0,
            ),
        ]

        with tempfile.TemporaryDirectory() as tmpdir:
            for idx, (delimiter, rows, capacity) in enumerate(csv_payloads):
                csv_path = Path(tmpdir) / f"dataset_{idx}.csv"
                with csv_path.open("w", encoding="utf-8", newline="") as handle:
                    writer = csv.writer(handle, delimiter=delimiter)
                    writer.writerows(rows)

                with csv_path.open("r", encoding="utf-8", newline="") as handle:
                    reader = csv.DictReader(handle, delimiter=delimiter)
                    parsed_items = [
                        {
                            "nom": row.get("nom", row.get("Nom")),
                            "poids": float(row.get("poids", row.get("Poids"))),
                            "valeur": float(row.get("valeur", row.get("Valeur"))),
                        }
                        for row in reader
                    ]

                comp = compare_all_algorithms(parsed_items, capacity, params={"seed": 42})
                by_algo = {r["algorithm"]: r for r in comp["results"]}
                dp_val = by_algo["dynamic_programming"]["total_value"]
                bf_val = by_algo["brute_force"]["total_value"]
                self.assertAlmostEqual(dp_val, bf_val, places=6)

                for key in ALL_KEYS:
                    self.assertLessEqual(by_algo[key]["total_weight"], capacity + 1e-9)
                    self.assertLessEqual(by_algo[key]["total_value"], dp_val + 1e-9)
                    res = run_algorithm(parsed_items, capacity, key, params={"seed": 42})
                    _assert_solution_invariants(self, res, capacity, dp_val)

    def test_metaheuristics_on_decimal_items_and_monotonic_history(self) -> None:
        rng = random.Random(77)
        items = [
            {
                "nom": f"Objet_{i:02d}",
                "poids": round(rng.uniform(0.5, 8.5), 2),
                "valeur": round(rng.uniform(2.0, 30.0), 2),
            }
            for i in range(18)
        ]
        capacity = 28.75
        dp_res = run_algorithm(items, capacity, "dynamic_programming")
        dp_opt = dp_res["total_value"]

        for solver in (
            solve_simulated_annealing,
            solve_tabu_search,
            solve_genetic_algorithm,
            solve_binary_pso,
        ):
            res = solver(items, capacity, seed=123)
            self.assertLessEqual(res["total_weight"], capacity + 1e-9)
            self.assertLessEqual(res["total_value"], dp_opt + 1e-9)
            self.assertGreater(res["total_value"], 0.0)
            self.assertGreater(res["operations_count"], 0)
            history = res["history"]
            self.assertGreater(len(history), 1)
            for idx in range(len(history) - 1):
                self.assertGreaterEqual(
                    history[idx + 1]["best_value"],
                    history[idx]["best_value"] - 1e-9,
                )

    def test_large_dataset_dp_optimal_and_brute_force_bounded(self) -> None:
        rng = random.Random(99)
        items = [
            {
                "nom": f"Item_{i:02d}",
                "poids": round(rng.uniform(1.0, 15.0), 2),
                "valeur": round(rng.uniform(5.0, 50.0), 2),
            }
            for i in range(40)
        ]
        capacity = 120.5

        comp = compare_all_algorithms(items, capacity, params={"seed": 42})
        by_algo = {r["algorithm"]: r for r in comp["results"]}
        dp_val = by_algo["dynamic_programming"]["total_value"]
        bf_row = by_algo["brute_force"]

        self.assertEqual(bf_row["status_note"], SHINY_BRUTE_FORCE_LIMIT_NOTE)
        self.assertLess(bf_row["exec_time_ms"], 2000.0)
        for key in ALL_KEYS:
            self.assertLessEqual(by_algo[key]["total_weight"], capacity + 1e-9)
            self.assertLessEqual(by_algo[key]["total_value"], dp_val + 1e-9)

    def test_reticulate_column_dict_input_and_single_row_input(self) -> None:
        col_dict = {
            "nom": ["A", "B", "C"],
            "poids": [2.0, 3.0, 4.0],
            "valeur": [5.0, 8.0, 9.0],
        }
        dp_res = run_algorithm(col_dict, 5.0, "dynamic_programming")
        self.assertEqual(dp_res["total_value"], 13.0)
        self.assertEqual(dp_res["total_weight"], 5.0)

        res = run_algorithm(col_dict, 5.0, "simulated_annealing", {"seed": 7})
        self.assertLessEqual(res["total_weight"], 5.0 + 1e-9)
        self.assertLessEqual(res["total_value"], dp_res["total_value"] + 1e-9)

        single_row_dict = {"nom": "Unique", "poids": 3.0, "valeur": 10.0}
        res_single = run_algorithm(single_row_dict, 5.0, "genetic_algorithm", {"seed": 7})
        self.assertEqual(res_single["total_value"], 10.0)
        self.assertEqual(res_single["total_weight"], 3.0)

    def test_edge_cases_empty_zero_capacity_and_zero_weight(self) -> None:
        items_with_free = [
            {"nom": "Cadeau", "poids": 0.0, "valeur": 15.0},
            {"nom": "Lourd", "poids": 10.0, "valeur": 50.0},
        ]
        for key in ALL_KEYS:
            res_empty = run_algorithm([], 10.0, key)
            self.assertEqual(res_empty["total_value"], 0.0)
            self.assertEqual(res_empty["total_weight"], 0.0)

            res_free = run_algorithm(items_with_free, 0.0, key)
            self.assertEqual(res_free["total_value"], 15.0)
            self.assertEqual(res_free["total_weight"], 0.0)


if __name__ == "__main__":
    unittest.main()
