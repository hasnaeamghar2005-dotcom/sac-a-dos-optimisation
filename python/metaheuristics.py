"""Les 4 métaheuristiques binaires (0/1) pour le problème du Sac à Dos.

Chaque algorithme est structuré et commenté à des fins pédagogiques :
- Recuit Simulé (Simulated Annealing)
- Recherche Tabou (Tabu Search)
- Algorithme Génétique (Genetic Algorithm)
- Essaim de Particules Binaire (Binary PSO)

Toutes utilisent la réparation gloutonne (`python/repair.py`) pour respecter
strictement la contrainte de capacité W à chaque étape.
"""

from __future__ import annotations

from collections import deque
import math
import random
from time import perf_counter
from typing import Any

from python.repair import (
    PreparedKnapsack,
    build_result_from_bits,
    prepare_problem,
    repair_solution,
    scale_value_to_float,
)

TABU_NEIGHBORHOOD_WORK_BUDGET = 6_000_000


def _tabu_iteration_budget(n: int, max_iterations: int) -> int:
    requested = max(1, int(max_iterations))
    estimated_work_per_iteration = max(1, n * n)
    work_limited_iterations = max(
        1, TABU_NEIGHBORHOOD_WORK_BUDGET // estimated_work_per_iteration
    )
    return min(requested, work_limited_iterations)


def _initial_feasible_bits(
    problem: PreparedKnapsack, rng: random.Random
) -> tuple[list[int], int, int]:
    """Génère une solution binaire initiale aléatoire puis la répare gloutonnement."""
    raw_bits = [rng.randint(0, 1) for _ in range(problem.n)]
    return repair_solution(raw_bits, problem, fill_remaining=True)


def solve_simulated_annealing(
    items: list[dict[str, Any]],
    capacity: float,
    initial_temp: float = 100.0,
    cooling_rate: float = 0.92,
    min_temp: float = 0.1,
    iterations_per_temp: int = 20,
    seed: int = 42,
    prepared_problem: PreparedKnapsack | None = None,
) -> dict[str, Any]:
    """Résout le Sac à Dos 0/1 par Recuit Simulé (Simulated Annealing).

    Principe :
    - On part d'une solution réalisable et d'une température élevée T.
    - À chaque température, on explore des voisins par basculement d'un bit (0 <-> 1).
    - Un voisin meilleur est toujours accepté (`delta >= 0`).
    - Un voisin moins bon peut être accepté avec probabilité `exp(delta / T)` pour
      sortir des optimums locaux ; cette probabilité diminue quand T refroidit.
    """
    started = perf_counter()
    problem = prepared_problem or prepare_problem(items, capacity)
    if problem.n == 0 or problem.cap_int == 0:
        return build_result_from_bits(
            problem, [], (perf_counter() - started) * 1000.0, 1, []
        )

    rng = random.Random(int(seed))
    temp = max(0.2, float(initial_temp))
    alpha = min(0.99, max(0.5, float(cooling_rate)))
    t_min = max(1e-3, float(min_temp))
    iters_per_t = max(1, int(iterations_per_temp))

    # Solution initiale réalisable (respecte strictement la capacité W)
    cur_bits, cur_val, _ = _initial_feasible_bits(problem, rng)
    best_bits = list(cur_bits)
    best_val = cur_val

    # Facteur de normalisation pour rendre la probabilité d'acceptation indépendante
    # de l'échelle des valeurs (ex: valeurs en euros vs milliers d'euros).
    value_ref = max(1.0, float(sum(problem.v_ints)) / max(1, problem.n))

    operations = 1
    step = 0
    history: list[dict[str, Any]] = [
        {"iteration": 0, "best_value": scale_value_to_float(best_val, problem)}
    ]

    # Boucle `while` de refroidissement : s'arrête lorsque la température passe sous `t_min`
    while temp > t_min:
        # Boucle `for` d'exploration à température constante (équilibre thermique)
        for _ in range(iters_per_t):
            operations += 1
            neighbor = list(cur_bits)

            # Choix aléatoire d'un objet à inverser (0 -> 1 ou 1 -> 0)
            flip_idx = rng.randrange(problem.n)
            neighbor[flip_idx] = 1 - neighbor[flip_idx]

            # Réparation par suppression uniquement (`fill_remaining=False`) pour permettre
            # au voisinage d'explorer librement même quand un objet est retiré.
            cand_bits, cand_val, _ = repair_solution(
                neighbor, problem, fill_remaining=False
            )

            delta = cand_val - cur_val
            # Condition `if / else` de Metropolis :
            # - Si le voisin améliore ou égale la solution courante -> on accepte
            # - Sinon -> acceptation probabiliste selon exp(delta_norm / temp)
            if delta >= 0:
                cur_bits = cand_bits
                cur_val = cand_val
            else:
                norm_delta = (delta / value_ref) * 20.0
                exponent = max(-700.0, norm_delta / temp)
                if rng.random() < math.exp(exponent):
                    cur_bits = cand_bits
                    cur_val = cand_val

            # Mise à jour de la meilleure solution globale mémorisée
            if cur_val > best_val:
                best_val = cur_val
                best_bits = list(cur_bits)

        step += 1
        history.append(
            {"iteration": step, "best_value": scale_value_to_float(best_val, problem)}
        )
        temp *= alpha

    elapsed_ms = (perf_counter() - started) * 1000.0
    return build_result_from_bits(problem, best_bits, elapsed_ms, operations, history)


def solve_tabu_search(
    items: list[dict[str, Any]],
    capacity: float,
    max_iterations: int = 120,
    tabu_tenure: int = 7,
    seed: int = 42,
    prepared_problem: PreparedKnapsack | None = None,
) -> dict[str, Any]:
    """Résout le Sac à Dos 0/1 par Recherche Tabou (Tabu Search).

    Principe :
    - À chaque itération, on examine tout le voisinage à distance 1 (inversion d'un objet).
    - Une liste tabou (`collections.deque` FIFO) mémorise les derniers indices modifiés
      pour interdire de revenir immédiatement en arrière (éviter les cycles).
    - Critère d'aspiration : un mouvement tabou reste autorisé s'il bat le record global.
    """
    started = perf_counter()
    problem = prepared_problem or prepare_problem(items, capacity)
    if problem.n == 0 or problem.cap_int == 0:
        return build_result_from_bits(
            problem, [], (perf_counter() - started) * 1000.0, 1, []
        )

    rng = random.Random(int(seed))
    n_iters = _tabu_iteration_budget(problem.n, max_iterations)
    tenure = max(1, min(problem.n, int(tabu_tenure)))

    cur_bits, cur_val, _ = _initial_feasible_bits(problem, rng)
    best_bits = list(cur_bits)
    best_val = cur_val

    # `deque` à taille fixe : quand un nouvel indice entre, le plus ancien sort automatiquement
    tabu_list: deque[int] = deque(maxlen=tenure)
    operations = 1
    history: list[dict[str, Any]] = [
        {"iteration": 0, "best_value": scale_value_to_float(best_val, problem)}
    ]

    # Boucle `for` principale des itérations de recherche locale
    for iteration in range(1, n_iters + 1):
        best_neighbor_bits: list[int] | None = None
        best_neighbor_val = -1
        best_move_idx: int | None = None

        # Boucle `for` sur les n voisins possibles (inversion de l'objet `idx`)
        for idx in range(problem.n):
            operations += 1
            neighbor = list(cur_bits)
            neighbor[idx] = 1 - neighbor[idx]
            cand_bits, cand_val, _ = repair_solution(
                neighbor, problem, fill_remaining=False
            )

            is_tabu = idx in tabu_list
            # Condition `if` combinant statut tabou et critère d'aspiration :
            # On autorise le voisin s'il n'est pas tabou OU s'il améliore `best_val`
            if (not is_tabu) or (cand_val > best_val):
                if cand_val > best_neighbor_val:
                    best_neighbor_val = cand_val
                    best_neighbor_bits = cand_bits
                    best_move_idx = idx

        # Si aucun mouvement admissible n'existe, on stoppe proprement
        if best_neighbor_bits is None or best_move_idx is None:
            break

        # On accepte le meilleur voisin admissible (même s'il dégrade `cur_val`)
        cur_bits = best_neighbor_bits
        cur_val = best_neighbor_val
        tabu_list.append(best_move_idx)

        if cur_val > best_val:
            best_val = cur_val
            best_bits = list(cur_bits)

        history.append(
            {
                "iteration": iteration,
                "best_value": scale_value_to_float(best_val, problem),
            }
        )

    elapsed_ms = (perf_counter() - started) * 1000.0
    return build_result_from_bits(problem, best_bits, elapsed_ms, operations, history)


def _tournament_select(
    population: list[list[int]],
    fitnesses: list[int],
    rng: random.Random,
    k: int = 3,
) -> list[int]:
    """Sélection par tournoi : tire `k` individus au hasard et renvoie le meilleur."""
    pop_size = len(population)
    best_idx = rng.randrange(pop_size)
    for _ in range(min(k, pop_size) - 1):
        challenger = rng.randrange(pop_size)
        if fitnesses[challenger] > fitnesses[best_idx]:
            best_idx = challenger
    return population[best_idx]


def solve_genetic_algorithm(
    items: list[dict[str, Any]],
    capacity: float,
    population_size: int = 40,
    generations: int = 50,
    crossover_rate: float = 0.8,
    mutation_rate: float = 0.05,
    seed: int = 42,
    prepared_problem: PreparedKnapsack | None = None,
) -> dict[str, Any]:
    """Résout le Sac à Dos 0/1 par Algorithme Génétique (Genetic Algorithm).

    Principe :
    - Une population de chromosomes binaires (0/1) évolue sur plusieurs générations.
    - Chaque individu est réparé gloutonnement pour garantir sa faisabilité.
    - Opérateurs : Élitisme (conservation du meilleur), Sélection par tournoi,
      Croisement à 1 point, et Mutation par inversion de bits.
    """
    started = perf_counter()
    problem = prepared_problem or prepare_problem(items, capacity)
    if problem.n == 0 or problem.cap_int == 0:
        return build_result_from_bits(
            problem, [], (perf_counter() - started) * 1000.0, 1, []
        )

    rng = random.Random(int(seed))
    pop_size = max(4, int(population_size))
    n_gens = max(1, int(generations))
    p_cross = min(1.0, max(0.0, float(crossover_rate)))
    p_mut = min(1.0, max(0.0, float(mutation_rate)))

    population: list[list[int]] = []
    fitnesses: list[int] = []
    operations = 0

    # Initialisation de la population : chromosomes aléatoires réparés gloutonnement
    for _ in range(pop_size):
        operations += 1
        chrom, fit, _ = _initial_feasible_bits(problem, rng)
        population.append(chrom)
        fitnesses.append(fit)

    best_idx = max(range(pop_size), key=lambda i: fitnesses[i])
    best_bits = list(population[best_idx])
    best_val = fitnesses[best_idx]
    history: list[dict[str, Any]] = [
        {"iteration": 0, "best_value": scale_value_to_float(best_val, problem)}
    ]

    # Boucle `for` sur les générations successives
    for gen in range(1, n_gens + 1):
        # Élitisme : le meilleur individu survit tel quel dans la génération suivante
        elite_idx = max(range(pop_size), key=lambda i: fitnesses[i])
        next_population: list[list[int]] = [list(population[elite_idx])]
        next_fitnesses: list[int] = [fitnesses[elite_idx]]

        # Boucle `while` pour remplir le reste de la population par reproduction
        while len(next_population) < pop_size:
            parent1 = _tournament_select(population, fitnesses, rng)
            parent2 = _tournament_select(population, fitnesses, rng)

            # Condition `if / else` de croisement en 1 point
            if problem.n >= 2 and rng.random() < p_cross:
                cut = rng.randint(1, problem.n - 1)
                child1 = parent1[:cut] + parent2[cut:]
                child2 = parent2[:cut] + parent1[cut:]
            else:
                child1 = list(parent1)
                child2 = list(parent2)

            # Mutation bit-flip puis réparation gloutonne sur chaque enfant
            for child in (child1, child2):
                if len(next_population) >= pop_size:
                    break
                for gene_idx in range(problem.n):
                    if rng.random() < p_mut:
                        child[gene_idx] = 1 - child[gene_idx]

                operations += 1
                repaired_child, child_fit, _ = repair_solution(
                    child, problem, fill_remaining=True
                )
                next_population.append(repaired_child)
                next_fitnesses.append(child_fit)

                if child_fit > best_val:
                    best_val = child_fit
                    best_bits = list(repaired_child)

        population = next_population
        fitnesses = next_fitnesses
        history.append(
            {"iteration": gen, "best_value": scale_value_to_float(best_val, problem)}
        )

    elapsed_ms = (perf_counter() - started) * 1000.0
    return build_result_from_bits(problem, best_bits, elapsed_ms, operations, history)


def solve_binary_pso(
    items: list[dict[str, Any]],
    capacity: float,
    swarm_size: int = 30,
    iterations: int = 50,
    inertia: float = 0.7,
    c1: float = 1.5,
    c2: float = 1.5,
    v_max: float = 4.0,
    seed: int = 42,
    prepared_problem: PreparedKnapsack | None = None,
) -> dict[str, Any]:
    """Résout le Sac à Dos 0/1 par Essaim de Particules Binaire (Binary PSO).

    Principe (Kennedy & Eberhart) :
    - Chaque particule possède une position binaire `x` (0/1) et une vitesse continue `v`.
    - La vitesse est attirée vers son meilleur souvenir (`pbest`) et le meilleur global (`gbest`).
    - La fonction sigmoïde `S(v) = 1 / (1 + exp(-v))` transforme la vitesse en probabilité
      que chaque bit passe à 1, suivie d'une réparation gloutonne pour respecter W.
    """
    started = perf_counter()
    problem = prepared_problem or prepare_problem(items, capacity)
    if problem.n == 0 or problem.cap_int == 0:
        return build_result_from_bits(
            problem, [], (perf_counter() - started) * 1000.0, 1, []
        )

    rng = random.Random(int(seed))
    n_particles = max(2, int(swarm_size))
    n_iters = max(1, int(iterations))
    w_inertia = float(inertia)
    c_cog = float(c1)
    c_soc = float(c2)
    vmax = max(0.5, float(v_max))

    positions: list[list[int]] = []
    velocities: list[list[float]] = []
    pbest_positions: list[list[int]] = []
    pbest_values: list[int] = []
    operations = 0

    # Initialisation des particules (positions réparées + vitesses aléatoires dans [-1, 1])
    for _ in range(n_particles):
        operations += 1
        pos, val, _ = _initial_feasible_bits(problem, rng)
        vel = [rng.uniform(-1.0, 1.0) for _ in range(problem.n)]
        positions.append(pos)
        velocities.append(vel)
        pbest_positions.append(list(pos))
        pbest_values.append(val)

    best_idx = max(range(n_particles), key=lambda i: pbest_values[i])
    gbest_position = list(pbest_positions[best_idx])
    gbest_value = pbest_values[best_idx]
    history: list[dict[str, Any]] = [
        {"iteration": 0, "best_value": scale_value_to_float(gbest_value, problem)}
    ]

    # Boucle `for` des itérations de déplacement de l'essaim
    for iteration in range(1, n_iters + 1):
        # Boucle `for` sur chaque particule de l'essaim
        for p in range(n_particles):
            pos = positions[p]
            vel = velocities[p]
            pbest = pbest_positions[p]
            new_bits = [0] * problem.n

            # Boucle `for` sur chaque dimension `d` (chaque objet du sac à dos)
            for d in range(problem.n):
                r1 = rng.random()
                r2 = rng.random()
                # Équation de mise à jour de la vitesse PSO
                v_new = (
                    w_inertia * vel[d]
                    + c_cog * r1 * (pbest[d] - pos[d])
                    + c_soc * r2 * (gbest_position[d] - pos[d])
                )
                # Bornage de la vitesse dans [-vmax, +vmax]
                if v_new > vmax:
                    v_new = vmax
                elif v_new < -vmax:
                    v_new = -vmax
                vel[d] = v_new

                # Transfert sigmoïde : convertit la vitesse continue en probabilité dans ]0, 1[
                prob = 1.0 / (1.0 + math.exp(-v_new))
                new_bits[d] = 1 if rng.random() < prob else 0

            # Réparation gloutonne pour garantir le respect strict de la capacité W
            operations += 1
            repaired_pos, val, _ = repair_solution(
                new_bits, problem, fill_remaining=True
            )
            positions[p] = repaired_pos

            # Mise à jour des meilleurs souvenirs (`pbest` personnel et `gbest` global)
            if val > pbest_values[p]:
                pbest_values[p] = val
                pbest_positions[p] = list(repaired_pos)
                if val > gbest_value:
                    gbest_value = val
                    gbest_position = list(repaired_pos)

        history.append(
            {
                "iteration": iteration,
                "best_value": scale_value_to_float(gbest_value, problem),
            }
        )

    elapsed_ms = (perf_counter() - started) * 1000.0
    return build_result_from_bits(
        problem, gbest_position, elapsed_ms, operations, history
    )
