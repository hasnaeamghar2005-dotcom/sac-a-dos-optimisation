"""Industrial-grade pure Python algorithms for the 0/1 knapsack problem."""

from __future__ import annotations

from bisect import bisect_right
from dataclasses import dataclass
from decimal import Decimal
import heapq
from itertools import combinations
from math import gcd, isfinite
from time import perf_counter
from typing import Any, Callable


Item = dict[str, Any]
Solution = tuple[list[Item], float, float, float]
DetailedSolution = tuple[list[Item], float, float, float, str | None]
MetricsSolution = tuple[list[Item], float, float, float, int, str | None]


@dataclass(frozen=True)
class PreparedKnapsack:
    """Représentation commune, normalisée et mise à l'échelle du problème."""

    cap_dec: Decimal
    auto_included: list[Item]
    work_items: list[Item]
    cap_int: int
    w_ints: list[int]
    v_ints: list[int]
    v_scale: int

    @property
    def n(self) -> int:
        return len(self.work_items)


BRUTE_FORCE_MAX_EXACT_ITEMS = 22
BRUTE_FORCE_ITERATION_BUDGET = 500_000
BRUTE_FORCE_LIMIT_MSG = (
    "Limite atteinte (n > 22) — Calcul exact arrêté pour éviter le gel"
)
DP_MAX_SCALED_CAPACITY = 200_000
CALIBRATION_MAX_ITEMS = 50
CALIBRATION_MAX_CAPACITY = Decimal(1000)
CALIBRATION_RUNS = 10
CALIBRATION_SINGLE_RUN_GUARD_MS = 25.0


def _validate_capacity(capacity: float) -> Decimal:
    try:
        cap_float = float(capacity)
    except (TypeError, ValueError) as error:
        raise ValueError("La capacité doit être un nombre fini positif ou nul.") from error
    if not isfinite(cap_float) or cap_float < 0:
        raise ValueError("La capacité doit être un nombre fini positif ou nul.")
    return Decimal(str(cap_float))


def _preprocess_items(
    items: list[Item], capacity: float
) -> tuple[Decimal, list[Item], list[Item]]:
    """Validate capacity, filter invalid/oversized items, isolate 0-weight positive items, and sort deterministically."""
    cap_dec = _validate_capacity(capacity)
    auto_included: list[Item] = []
    work_items: list[Item] = []

    for index, item in enumerate(items):
        if not isinstance(item, dict):
            raise TypeError(f"L'objet à l'index {index} doit être un dictionnaire.")
        if "nom" not in item or "poids" not in item or "valeur" not in item:
            raise ValueError(
                f"L'objet à l'index {index} doit contenir « nom », « poids » et « valeur »."
            )
        try:
            weight = float(item["poids"])
            value = float(item["valeur"])
        except (TypeError, ValueError) as error:
            raise ValueError(
                f"Le poids et la valeur de l'objet à l'index {index} doivent être numériques."
            ) from error

        if not isfinite(weight) or not isfinite(value):
            continue
        if value < 0 or weight < 0:
            continue

        w_dec = Decimal(str(weight))
        v_dec = Decimal(str(value))

        if w_dec == 0:
            if v_dec > 0:
                auto_included.append(
                    {
                        "nom": str(item["nom"]),
                        "poids": weight,
                        "valeur": value,
                    }
                )
            continue

        if v_dec <= 0:
            continue

        if w_dec > cap_dec:
            continue

        work_items.append(
            {
                "nom": str(item["nom"]),
                "poids": weight,
                "valeur": value,
            }
        )

    auto_included.sort(
        key=lambda item: (-Decimal(str(item["valeur"])), str(item["nom"]))
    )

    work_items.sort(
        key=lambda item: (
            -(Decimal(str(item["valeur"])) / Decimal(str(item["poids"]))),
            -Decimal(str(item["valeur"])),
            Decimal(str(item["poids"])),
            str(item["nom"]),
        )
    )
    return cap_dec, auto_included, work_items


def _scale_to_ints(
    cap_dec: Decimal, work_items: list[Item]
) -> tuple[int, list[int], list[int]]:
    """Scale capacities, weights, and values to exact integers using Decimal exponents."""
    w_decs = [cap_dec] + [Decimal(str(item["poids"])) for item in work_items]
    v_decs = [Decimal(str(item["valeur"])) for item in work_items]

    w_places = max(0, max(-num.as_tuple().exponent for num in w_decs))
    v_places = max(0, max((-num.as_tuple().exponent for num in v_decs), default=0))

    w_scale = 10**w_places
    v_scale = 10**v_places

    cap_int = int(cap_dec * w_scale)
    w_ints = [int(Decimal(str(item["poids"])) * w_scale) for item in work_items]
    v_ints = [int(Decimal(str(item["valeur"])) * v_scale) for item in work_items]

    return cap_int, w_ints, v_ints


def prepare_problem(items: list[Item], capacity: float) -> PreparedKnapsack:
    """Nettoie, trie et met à l'échelle une instance pour la réutiliser entre solveurs."""
    cap_dec, auto_included, work_items = _preprocess_items(items, capacity)
    if not work_items or cap_dec == 0:
        return PreparedKnapsack(
            cap_dec=cap_dec,
            auto_included=auto_included,
            work_items=work_items,
            cap_int=0,
            w_ints=[],
            v_ints=[],
            v_scale=1,
        )

    v_decs = [Decimal(str(item["valeur"])) for item in work_items]
    v_places = max(0, max((-num.as_tuple().exponent for num in v_decs), default=0))
    cap_int, w_ints, v_ints = _scale_to_ints(cap_dec, work_items)
    return PreparedKnapsack(
        cap_dec=cap_dec,
        auto_included=auto_included,
        work_items=work_items,
        cap_int=cap_int,
        w_ints=w_ints,
        v_ints=v_ints,
        v_scale=10**v_places,
    )


def _build_metrics_solution(
    auto_included: list[Item],
    work_items: list[Item],
    selected_indices: list[int],
    exec_time_ms: float,
    operations_count: int,
    status_note: str | None = None,
) -> MetricsSolution:
    combined = [dict(item) for item in auto_included] + [
        dict(work_items[idx]) for idx in selected_indices
    ]
    combined.sort(
        key=lambda item: (
            str(item["nom"]),
            Decimal(str(item["poids"])),
            Decimal(str(item["valeur"])),
        )
    )
    total_value = float(
        sum((Decimal(str(item["valeur"])) for item in combined), Decimal(0))
    )
    total_weight = float(
        sum((Decimal(str(item["poids"])) for item in combined), Decimal(0))
    )
    return (
        combined,
        total_value,
        total_weight,
        exec_time_ms,
        operations_count,
        status_note,
    )


def _run_calibrated(
    n_total_items: int,
    cap_dec: Decimal,
    runner: Callable[[], tuple[list[int], int, str | None]],
) -> tuple[list[int], float, int, str | None]:
    """Run solver over a 10-pass minimum calibration loop when n <= 50 and W <= 1000."""
    should_calibrate = (
        n_total_items <= CALIBRATION_MAX_ITEMS and cap_dec <= CALIBRATION_MAX_CAPACITY
    )
    started = perf_counter()
    selected_indices, operations_count, status_note = runner()
    min_ms = (perf_counter() - started) * 1000.0

    if should_calibrate and min_ms < CALIBRATION_SINGLE_RUN_GUARD_MS:
        for _ in range(CALIBRATION_RUNS - 1):
            iter_start = perf_counter()
            selected_indices, operations_count, status_note = runner()
            elapsed_ms = (perf_counter() - iter_start) * 1000.0
            if elapsed_ms < min_ms:
                min_ms = elapsed_ms

    return selected_indices, min_ms, operations_count, status_note


def _greedy_plus_one_indices(
    cap_int: int, w_ints: list[int], v_ints: list[int]
) -> tuple[int, int, list[int], int]:
    """Compute Greedy+1 (max of ratio-greedy and best single feasible item) with operation count."""
    n = len(w_ints)
    if n == 0 or cap_int <= 0:
        return 0, 0, [], 1

    operations = 0
    g_val = 0
    g_wt = 0
    g_indices: list[int] = []
    for idx in range(n):
        operations += 1
        wi = w_ints[idx]
        if g_wt + wi <= cap_int:
            g_wt += wi
            g_val += v_ints[idx]
            g_indices.append(idx)

    best_single_idx = 0
    s_val = v_ints[0]
    s_wt = w_ints[0]
    operations += 1
    for idx in range(1, n):
        operations += 1
        vi = v_ints[idx]
        wi = w_ints[idx]
        if vi > s_val or (vi == s_val and wi < s_wt):
            s_val = vi
            s_wt = wi
            best_single_idx = idx

    if s_val > g_val or (s_val == g_val and s_wt < g_wt):
        return s_val, s_wt, [best_single_idx], operations
    return g_val, g_wt, g_indices, operations


def _branch_and_bound_indices(
    cap_int: int, w_ints: list[int], v_ints: list[int]
) -> tuple[list[int], int]:
    """Iterative Best-First Search Branch & Bound using heapq (zero recursion)."""
    n = len(w_ints)
    if n == 0 or cap_int <= 0:
        return [], 1

    prefix_w = [0] * (n + 1)
    prefix_v = [0] * (n + 1)
    for i in range(n):
        prefix_w[i + 1] = prefix_w[i] + w_ints[i]
        prefix_v[i + 1] = prefix_v[i] + v_ints[i]

    def upper_bound(start: int, cur_wt: int, cur_val: int) -> int:
        room_total = cap_int - cur_wt
        if room_total <= 0 or start >= n:
            return cur_val
        target = prefix_w[start] + room_total
        idx = bisect_right(prefix_w, target, start, n + 1)
        full_end = idx - 1
        bound = cur_val + (prefix_v[full_end] - prefix_v[start])
        if full_end < n:
            rem = target - prefix_w[full_end]
            if rem > 0:
                bound += (v_ints[full_end] * rem) // w_ints[full_end]
        return bound

    best_val, best_wt, g_indices, operations = _greedy_plus_one_indices(
        cap_int, w_ints, v_ints
    )
    best_mask = 0
    for idx in g_indices:
        best_mask |= 1 << idx

    root_bound = upper_bound(0, 0, 0)
    if root_bound < best_val or (root_bound == best_val and 0 >= best_wt and best_val > 0):
        return [i for i in range(n) if (best_mask >> i) & 1], operations + 1

    # Heap entries: (-bound, level, cur_wt, -cur_val, mask)
    heap: list[tuple[int, int, int, int, int]] = [(-root_bound, 0, 0, 0, 0)]

    while heap:
        neg_bound, level, cur_wt, neg_cur_val, mask = heapq.heappop(heap)
        operations += 1
        bound = -neg_bound
        cur_val = -neg_cur_val

        if bound < best_val or (bound == best_val and cur_wt >= best_wt):
            continue
        if level >= n:
            continue

        # Branch 1: include item `level`
        wi = w_ints[level]
        if cur_wt + wi <= cap_int:
            inc_wt = cur_wt + wi
            inc_val = cur_val + v_ints[level]
            inc_mask = mask | (1 << level)
            if inc_val > best_val or (inc_val == best_val and inc_wt < best_wt):
                best_val = inc_val
                best_wt = inc_wt
                best_mask = inc_mask

            next_level = level + 1
            if next_level < n:
                inc_bound = upper_bound(next_level, inc_wt, inc_val)
                if inc_bound > best_val or (
                    inc_bound == best_val and inc_wt < best_wt
                ):
                    heapq.heappush(
                        heap,
                        (-inc_bound, next_level, inc_wt, -inc_val, inc_mask),
                    )

        # Branch 2: exclude item `level`
        next_level = level + 1
        if next_level < n:
            exc_bound = upper_bound(next_level, cur_wt, cur_val)
            if exc_bound > best_val or (exc_bound == best_val and cur_wt < best_wt):
                heapq.heappush(
                    heap,
                    (-exc_bound, next_level, cur_wt, -cur_val, mask),
                )

    return [i for i in range(n) if (best_mask >> i) & 1], operations


def solve_brute_force_with_details(
    items: list[Item],
    capacity: float,
    prepared_problem: PreparedKnapsack | None = None,
) -> MetricsSolution:
    """Bounded exhaustive search with CPU calibration and exact operation counter."""
    problem = prepared_problem or prepare_problem(items, capacity)
    cap_dec = problem.cap_dec
    auto_included = problem.auto_included
    work_items = problem.work_items
    n = len(work_items)
    if n == 0 or cap_dec == 0:
        return _build_metrics_solution(auto_included, work_items, [], 0.0, 1, None)

    cap_int = problem.cap_int
    w_ints = problem.w_ints
    v_ints = problem.v_ints

    def _run_once() -> tuple[list[int], int, str | None]:
        status_note: str | None = None
        best_indices: tuple[int, ...] = ()
        best_val = 0
        best_wt = 0
        iterations = 0
        budget_reached = False

        if n > BRUTE_FORCE_MAX_EXACT_ITEMS:
            g_val, g_wt, g_list, seed_ops = _greedy_plus_one_indices(
                cap_int, w_ints, v_ints
            )
            best_val = g_val
            best_wt = g_wt
            best_indices = tuple(g_list)
            iterations += seed_ops

        for size in range(1, n + 1):
            for indices in combinations(range(n), size):
                if (
                    n > BRUTE_FORCE_MAX_EXACT_ITEMS
                    and iterations >= BRUTE_FORCE_ITERATION_BUDGET
                ):
                    budget_reached = True
                    status_note = BRUTE_FORCE_LIMIT_MSG
                    break
                iterations += 1

                weight = 0
                for idx in indices:
                    weight += w_ints[idx]
                if weight <= cap_int:
                    value = 0
                    for idx in indices:
                        value += v_ints[idx]
                    if value > best_val or (
                        value == best_val
                        and (
                            weight < best_wt
                            or (weight == best_wt and indices < best_indices)
                        )
                    ):
                        best_val = value
                        best_wt = weight
                        best_indices = indices
            if budget_reached:
                break

        return list(best_indices), iterations, status_note

    selected_indices, min_ms, ops, status_note = _run_calibrated(
        len(items), cap_dec, _run_once
    )
    return _build_metrics_solution(
        auto_included, work_items, selected_indices, min_ms, ops, status_note
    )


def solve_brute_force_with_status(
    items: list[Item], capacity: float
) -> DetailedSolution:
    """Bounded exhaustive search returning (selected_items, val, wt, ms, status_note)."""
    selected, val, wt, ms, _, status_note = solve_brute_force_with_details(
        items, capacity
    )
    return selected, val, wt, ms, status_note


def solve_brute_force(items: list[Item], capacity: float) -> Solution:
    """Test subsets (exact for n <= 22, bounded 500k budget for n > 22)."""
    selected, val, wt, ms, _, _ = solve_brute_force_with_details(items, capacity)
    return selected, val, wt, ms


def solve_dynamic_programming_with_details(
    items: list[Item],
    capacity: float,
    prepared_problem: PreparedKnapsack | None = None,
) -> MetricsSolution:
    """Memory-optimized 1D DP with calibration, exact operation count, and B&B fallback."""
    problem = prepared_problem or prepare_problem(items, capacity)
    cap_dec = problem.cap_dec
    auto_included = problem.auto_included
    work_items = problem.work_items
    n = len(work_items)
    if n == 0 or cap_dec == 0:
        return _build_metrics_solution(auto_included, work_items, [], 0.0, 1, None)

    cap_int = problem.cap_int
    w_ints = problem.w_ints
    v_ints = problem.v_ints
    common_divisor = gcd(cap_int, *w_ints)
    if common_divisor > 1:
        cap_dp = cap_int // common_divisor
        w_dp = [w // common_divisor for w in w_ints]
    else:
        cap_dp = cap_int
        w_dp = w_ints

    use_bb_fallback = cap_dp > DP_MAX_SCALED_CAPACITY or (n * cap_dp > 2_000_000)

    def _run_once() -> tuple[list[int], int, str | None]:
        if use_bb_fallback:
            selected_indices, ops = _branch_and_bound_indices(cap_int, w_ints, v_ints)
            return selected_indices, ops, None

        dp_val = [0] * (cap_dp + 1)
        dp_mask = [0] * (cap_dp + 1)
        max_reachable = 0
        operations = 0

        for idx in range(n):
            wi = w_dp[idx]
            vi = v_ints[idx]
            bit = 1 << idx
            prev_max = max_reachable
            max_reachable = min(cap_dp, prev_max + wi)
            if max_reachable > prev_max:
                prev_val = dp_val[prev_max]
                prev_mask = dp_mask[prev_max]
                for fill in range(prev_max + 1, max_reachable + 1):
                    dp_val[fill] = prev_val
                    dp_mask[fill] = prev_mask
            for available in range(max_reachable, wi - 1, -1):
                operations += 1
                candidate = dp_val[available - wi] + vi
                if candidate > dp_val[available]:
                    dp_val[available] = candidate
                    dp_mask[available] = dp_mask[available - wi] | bit

        best_val = dp_val[max_reachable]
        min_optimal_w = max_reachable
        for available in range(max_reachable + 1):
            operations += 1
            if dp_val[available] == best_val:
                min_optimal_w = available
                break

        best_mask = dp_mask[min_optimal_w]
        selected_indices = [idx for idx in range(n) if (best_mask >> idx) & 1]
        return selected_indices, operations, None

    selected_indices, min_ms, ops, status_note = _run_calibrated(
        len(items), cap_dec, _run_once
    )
    return _build_metrics_solution(
        auto_included, work_items, selected_indices, min_ms, ops, status_note
    )


def solve_dynamic_programming(items: list[Item], capacity: float) -> Solution:
    """Memory-optimized 1D DP with exact decimal scaling and automatic B&B fallback for huge capacity."""
    selected, val, wt, ms, _, _ = solve_dynamic_programming_with_details(
        items, capacity
    )
    return selected, val, wt, ms


def solve_greedy_with_details(
    items: list[Item],
    capacity: float,
    prepared_problem: PreparedKnapsack | None = None,
) -> MetricsSolution:
    """Greedy+1 heuristic with CPU calibration and exact operation count."""
    problem = prepared_problem or prepare_problem(items, capacity)
    cap_dec = problem.cap_dec
    auto_included = problem.auto_included
    work_items = problem.work_items
    if not work_items or cap_dec == 0:
        return _build_metrics_solution(auto_included, work_items, [], 0.0, 1, None)

    cap_int = problem.cap_int
    w_ints = problem.w_ints
    v_ints = problem.v_ints

    def _run_once() -> tuple[list[int], int, str | None]:
        _, _, selected_indices, ops = _greedy_plus_one_indices(
            cap_int, w_ints, v_ints
        )
        return selected_indices, ops, None

    selected_indices, min_ms, ops, status_note = _run_calibrated(
        len(items), cap_dec, _run_once
    )
    return _build_metrics_solution(
        auto_included, work_items, selected_indices, min_ms, ops, status_note
    )


def solve_greedy(items: list[Item], capacity: float) -> Solution:
    """Greedy+1 heuristic: max of ratio-greedy and best single feasible item (50% worst-case guarantee)."""
    selected, val, wt, ms, _, _ = solve_greedy_with_details(items, capacity)
    return selected, val, wt, ms


def solve_branch_and_bound_with_details(
    items: list[Item], capacity: float
) -> MetricsSolution:
    """Iterative Best-First Branch & Bound with CPU calibration and exact operation count."""
    cap_dec, auto_included, work_items = _preprocess_items(items, capacity)
    if not work_items or cap_dec == 0:
        return _build_metrics_solution(auto_included, work_items, [], 0.0, 1, None)

    cap_int, w_ints, v_ints = _scale_to_ints(cap_dec, work_items)

    def _run_once() -> tuple[list[int], int, str | None]:
        selected_indices, ops = _branch_and_bound_indices(cap_int, w_ints, v_ints)
        return selected_indices, ops, None

    selected_indices, min_ms, ops, status_note = _run_calibrated(
        len(items), cap_dec, _run_once
    )
    return _build_metrics_solution(
        auto_included, work_items, selected_indices, min_ms, ops, status_note
    )


def solve_branch_and_bound(items: list[Item], capacity: float) -> Solution:
    """Exact iterative Best-First Branch & Bound with fractional relaxation upper bound."""
    selected, val, wt, ms, _, _ = solve_branch_and_bound_with_details(items, capacity)
    return selected, val, wt, ms
