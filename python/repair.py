"""Opérateur de réparation gloutonne et évaluation pour le Sac à Dos 0/1.

Ce module fournit les fonctions communes utilisées par les 4 métaheuristiques
binaires afin de garantir qu'aucune solution candidate ne dépasse la capacité W.
"""

from __future__ import annotations

from decimal import Decimal
import sys
from pathlib import Path
from typing import Any

# Assure l'import de python/algorithms.py quel que soit le répertoire d'exécution
_PROJECT_ROOT = Path(__file__).resolve().parent.parent
if str(_PROJECT_ROOT) not in sys.path:
    sys.path.insert(0, str(_PROJECT_ROOT))

from python.algorithms import (  # noqa: E402
    Item,
    PreparedKnapsack,
    _build_metrics_solution,
    prepare_problem,
)

def evaluate_bits(
    bits: list[int], problem: PreparedKnapsack
) -> tuple[int, int]:
    """Calcule (valeur_entière, poids_entier) d'un vecteur binaire 0/1."""
    total_val = 0
    total_wt = 0
    for idx, bit in enumerate(bits):
        if bit == 1:
            total_val += problem.v_ints[idx]
            total_wt += problem.w_ints[idx]
    return total_val, total_wt


def repair_solution(
    bits: list[int],
    problem: PreparedKnapsack,
    fill_remaining: bool = True,
) -> tuple[list[int], int, int]:
    """Répare un vecteur binaire 0/1 pour respecter strictement la capacité W.

    Stratégie en deux phases (profitant du tri par ratio v_i / w_i décroissant) :
    1. Phase de suppression (DROP) : si le poids total dépasse `cap_int`, on parcourt
       les objets de la fin vers le début (du ratio le plus faible au plus élevé) et
       on retire les objets sélectionnés (`1 -> 0`) jusqu'à revenir sous la capacité.
    2. Phase de complétion (FILL, optionnelle) : si `fill_remaining=True` et qu'il reste
       de la place dans le sac, on parcourt du début vers la fin (du meilleur ratio au
       moins bon) et on ajoute tout objet non pris qui tient encore dans la capacité.
    """
    n = problem.n
    repaired = [1 if b else 0 for b in bits[:n]]
    if len(repaired) < n:
        repaired.extend([0] * (n - len(repaired)))

    total_val, total_wt = evaluate_bits(repaired, problem)

    # Phase 1 : suppression des objets de plus faible ratio tant que poids > capacité
    if total_wt > problem.cap_int:
        for idx in range(n - 1, -1, -1):
            if repaired[idx] == 1:
                repaired[idx] = 0
                total_wt -= problem.w_ints[idx]
                total_val -= problem.v_ints[idx]
                if total_wt <= problem.cap_int:
                    break

    # Phase 2 : remplissage glouton de la capacité restante (du meilleur ratio au pire)
    if fill_remaining and total_wt < problem.cap_int:
        for idx in range(n):
            if repaired[idx] == 0:
                wi = problem.w_ints[idx]
                if total_wt + wi <= problem.cap_int:
                    repaired[idx] = 1
                    total_wt += wi
                    total_val += problem.v_ints[idx]

    return repaired, total_val, total_wt


def build_result_from_bits(
    problem: PreparedKnapsack,
    best_bits: list[int],
    exec_time_ms: float,
    operations_count: int,
    history: list[dict[str, Any]],
    status_note: str | None = None,
) -> dict[str, Any]:
    """Convertit un vecteur binaire optimal trouvé en dictionnaire de sortie standardisé."""
    selected_indices = [idx for idx, bit in enumerate(best_bits) if bit == 1]
    selected_items, total_value, total_weight, _, _, _ = _build_metrics_solution(
        auto_included=problem.auto_included,
        work_items=problem.work_items,
        selected_indices=selected_indices,
        exec_time_ms=exec_time_ms,
        operations_count=operations_count,
        status_note=status_note,
    )
    return {
        "selected_items": selected_items,
        "total_value": total_value,
        "total_weight": total_weight,
        "exec_time_ms": round(exec_time_ms, 4),
        "operations_count": int(operations_count),
        "status_note": status_note,
        "history": history,
    }


def scale_value_to_float(scaled_val: int, problem: PreparedKnapsack) -> float:
    """Convertit une valeur entière mise à l'échelle en flottant réel (avec auto_included)."""
    auto_val = sum(
        (Decimal(str(item["valeur"])) for item in problem.auto_included),
        Decimal(0),
    )
    return float(auto_val + (Decimal(scaled_val) / Decimal(problem.v_scale)))
