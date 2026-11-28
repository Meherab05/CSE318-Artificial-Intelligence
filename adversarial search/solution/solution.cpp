#include <algorithm>
#include <array>
#include <cstdlib>
#include <cstdio>
#include <ctime>
#include <iostream>
#include <string>
#include <vector>

using namespace std;

// Board setup: 6 pits per side, 4 starting stones each, INF for minimax bounds
const int PITS = 6;
const int START_STONES = 4;
const int NUM_HEURISTICS = 7;
const int INF = 1e9;

// playerMax[0] is closest to store (dist 1), playerMax[5] is furthest (dist 6)
// Board state: playerMax (my pits), playerMin (opponent pits), and store scores
struct State {
  array<int, PITS> playerMax;
  array<int, PITS> playerMin;
  int sumMaxside = PITS * START_STONES;
  int sumMinside = PITS * START_STONES;
  int binMax = 0;
  int binMin = 0;

  State() {
    playerMax.fill(START_STONES);
    playerMin.fill(START_STONES);
  }

  // Swaps board view so all logic can be written from Player Max perspective
  void flip() {
    swap(playerMax, playerMin);
    swap(sumMaxside, sumMinside);
    swap(binMax, binMin);
  }

  // Game over when either side has 0 stones left in pits
  bool isTerminal() const {
    return (sumMaxside == 0 || sumMinside == 0);
  }

  // End-game rule: collects remaining side stones into stores
  void sweep_leftovers() {
    binMax += sumMaxside;
    binMin += sumMinside;
    sumMaxside = 0;
    sumMinside = 0;
  }

  // Final score difference (my store - opponent store)
  int terminal_utility() const {
    return (binMax + sumMaxside) - (binMin + sumMinside);
  }
};

// Holds a move choice, the resulting state, extra turn flag, and capture info
struct Successor {
  State state;
  int binToSelect = -1;
  bool extra_turn = false;
  int stonesCaptured = 0;
  int evaluation = 0;
};

// Best move result returned by root search engine
struct SearchResult {
  int bestMove = -1;
  int maxDepth = 0;
  long long nodesEvaluated = 0;
};

// Final match metrics: scores, move count, nodes searched, max depth
struct MatchStats {
  int p1_score = 0, p2_score = 0, diff = 0, moves = 0;
  long long p1_nodes = 0, p2_nodes = 0;
  int p1_max_depth = 0;
};

// Bot configuration: heuristic choice, search depth, time limit, and weights
struct Agent {
  string name = "Agent";
  int heuristic = 1;
  int depth = 4;
  double time_limit = 0.0;
  vector<int> weights = {1, 1, 1, 1, 1, 1};
  bool enable_move_ordering = true;
};

// Tracks nodes evaluated and time limit during a search run
struct SearchContext {
  clock_t deadline = 0;
  bool time_limited = false;
  bool aborted = false;
  long long states_evaluated = 0;

  void start_timer(double timeSec) {
    time_limited = (timeSec > 0.0);
    aborted = false;
    if (time_limited) {
      deadline = clock() + (clock_t)(timeSec * CLOCKS_PER_SEC);
    }
  }

  bool is_time_up() {
    if (time_limited && clock() >= deadline) {
      aborted = true;
      return true;
    }
    return false;
  }
};

// Counts stones that are close enough to reach store in 1 move
int stones_close_to_storage(const array<int, PITS> &pits) {
  int count = 0;
  for (int i = 0; i < PITS; i++) {
    if (pits[i] > 0 && pits[i] <= (i + 1)) count += pits[i];
  }
  return count;
}

// Global heuristic evaluator from Player Max's perspective
int evaluate_state(int h, const State &state, bool moverIsMax, bool extra_turn,
                   int stonesCaptured, const vector<int> &w) {
  int diff_store = state.binMax - state.binMin;
  if (h == 1) return diff_store;

  int diff_side = state.sumMaxside - state.sumMinside;
  int h2 = w[0] * diff_store + w[1] * diff_side;
  if (h == 2) return h2;

  int extra_val = extra_turn ? (moverIsMax ? w[2] : -w[2]) : 0;
  int h3 = h2 + extra_val;
  if (h == 3) return h3;

  int cap_val = moverIsMax ? (w[3] * stonesCaptured) : (-w[3] * stonesCaptured);
  int h4 = h3 + cap_val;
  if (h == 4) return h4;

  int safe_diff = stones_close_to_storage(state.playerMax) - stones_close_to_storage(state.playerMin);
  int h5 = h4 + w[4] * safe_diff;
  if (h == 5) return h5;

  int h6 = h5 + w[5] * diff_store;
  if (h == 6) return h6;

  int empty_diff = 0;
  for (int i = 0; i < PITS; i++) {
    if (state.playerMax[i] == 0) empty_diff--;
    if (state.playerMin[i] == 0) empty_diff++;
  }
  int h7 = h6 + (w.size() > 6 ? w[6] : 1) * empty_diff;
  if (h == 7) return h7;

  return h7;
}

// Plays a move: sows stones counter-clockwise, handles extra turns & captures
Successor apply_move(State s, int pit) {
  int stones = s.playerMax[pit];
  s.playerMax[pit] = 0;

  bool onMaxSide = true;
  int idx = pit;
  bool extra_turn = false;
  int captured = 0;

  while (stones > 0) {
    if (onMaxSide) {
      idx--;
      if (idx < 0) {
        s.binMax++;
        stones--;
        extra_turn = (stones == 0);
        onMaxSide = false;
        idx = PITS;
      } else {
        s.playerMax[idx]++;
        stones--;
        if (stones == 0 && s.playerMax[idx] == 1 && s.playerMin[(PITS - 1) - idx] > 0) {
          captured = s.playerMin[(PITS - 1) - idx] + 1;
          s.binMax += captured;
          s.playerMin[(PITS - 1) - idx] = s.playerMax[idx] = 0;
        }
      }
    } else {
      idx--;
      if (idx < 0) {
        onMaxSide = true;
        idx = PITS;
      } else {
        s.playerMin[idx]++;
        stones--;
      }
    }
  }

  s.sumMaxside = s.sumMinside = 0;
  for (int x : s.playerMax) s.sumMaxside += x;
  for (int x : s.playerMin) s.sumMinside += x;

  return {s, pit, extra_turn, captured, 0};
}

// Generates legal moves for active player (flips state if Player Min)
vector<Successor> Successors(State state, bool isMax) {
  if (!isMax) {
    state.flip();
    auto succs = Successors(state, true);
    for (auto &s : succs) s.state.flip();
    return succs;
  }

  vector<Successor> successors;
  successors.reserve(PITS);
  for (int i = 0; i < PITS; i++) {
    if (state.playerMax[i] > 0) {
      successors.push_back(apply_move(state, i));
    }
  }
  return successors;
}

// Sorts candidate moves by heuristic score for faster alpha-beta pruning
void order_moves(vector<Successor> &succs, const Agent &agent, bool isMax) {
  if (!agent.enable_move_ordering) return;
  
  for (auto &s : succs) {
    s.evaluation = evaluate_state(agent.heuristic, s.state, isMax, s.extra_turn, s.stonesCaptured, agent.weights);
  }
  
  sort(succs.begin(), succs.end(), [isMax](const Successor &a, const Successor &b) {
    return isMax ? (a.evaluation > b.evaluation) : (a.evaluation < b.evaluation);
  });
}

// Minimax search with alpha-beta pruning and time budget check
int minimax(State state, const Agent &agent, SearchContext &ctx,
            int alpha, int beta, int depth, bool isMax,
            bool moverIsMax = true, bool extra_turn = false, int stonesCaptured = 0) {
  ctx.states_evaluated++;
  if (ctx.is_time_up()) return 0;
  if (state.isTerminal()) return state.terminal_utility();
  if (depth <= 0) return evaluate_state(agent.heuristic, state, moverIsMax, extra_turn, stonesCaptured, agent.weights);

  auto succs = Successors(state, isMax);
  order_moves(succs, agent, isMax);
  
  int v = isMax ? -INF : INF;
  for (const auto &s : succs) {
    int next_depth = s.extra_turn ? depth : (depth - 1);
    bool next_isMax = s.extra_turn ? isMax : !isMax;

    int res = minimax(s.state, agent, ctx, alpha, beta, next_depth, next_isMax, isMax, s.extra_turn, s.stonesCaptured);
    if (ctx.aborted) return 0;

    if (isMax) {
      v = max(v, res);
      if (v >= beta) return v;
      alpha = max(alpha, v);
    } else {
      v = min(v, res);
      if (v <= alpha) return v;
      beta = min(beta, v);
    }
  }
  return v;
}

// Root search: runs fixed depth or iterative deepening, ties broken randomly
SearchResult select_best_move(State state, const Agent &agent) {
  SearchResult result;
  auto succs = Successors(state, true);
  if (succs.empty()) return result;

  order_moves(succs, agent, true);

  SearchContext ctx;
  ctx.start_timer(agent.time_limit);

  int bestMove = succs[0].binToSelect;
  int max_d = (agent.time_limit > 0.0) ? 50 : agent.depth;
  result.maxDepth = 1;

  for (int d = (agent.time_limit > 0.0 ? 1 : agent.depth); d <= max_d; d++) {
    for (size_t i = 0; i < succs.size(); i++) {
      if (succs[i].binToSelect == bestMove) {
        swap(succs[0], succs[i]);
        break;
      }
    }

    int v = -INF;
    vector<int> best_moves;
    for (auto &s : succs) {
      int res = minimax(s.state, agent, ctx, -INF, INF, s.extra_turn ? d : (d - 1), s.extra_turn, true, s.extra_turn, s.stonesCaptured);
      if (ctx.aborted) break;
      
      if (res > v) {
        v = res;
        best_moves = {s.binToSelect};
      } else if (res == v) {
        best_moves.push_back(s.binToSelect);
      }
    }
    if (ctx.aborted) break;
    
    if (!best_moves.empty()) {
      bestMove = best_moves[rand() % best_moves.size()];
    }
    result.maxDepth = d;
    if (agent.time_limit <= 0.0) break;
  }

  result.bestMove = bestMove;
  result.nodesEvaluated = ctx.states_evaluated;
  return result;
}

// Plays a complete game between two Agents until terminal state
MatchStats play_match(const Agent &p1, const Agent &p2) {
  State state;
  MatchStats stats;

  auto execute_turn = [&](const Agent &activeAgent, bool is_p1) {
    if (!is_p1) state.flip();
    bool extra = true;

    while (extra && !state.isTerminal()) {
      SearchResult searchRes = select_best_move(state, activeAgent);
      if (searchRes.bestMove == -1) break;

      if (is_p1) {
        stats.p1_nodes += searchRes.nodesEvaluated;
        stats.p1_max_depth = max(stats.p1_max_depth, searchRes.maxDepth);
      } else {
        stats.p2_nodes += searchRes.nodesEvaluated;
      }
      stats.moves++;

      Successor succ = apply_move(state, searchRes.bestMove);
      state = succ.state;
      extra = succ.extra_turn;
    }
    if (!is_p1) state.flip();
  };

  while (!state.isTerminal()) {
    execute_turn(p1, true);
    if (state.isTerminal()) break;
    execute_turn(p2, false);
  }

  state.sweep_leftovers();
  stats.p1_score = state.binMax;
  stats.p2_score = state.binMin;
  stats.diff = state.binMax - state.binMin;
  return stats;
}

MatchStats play_match(int h1, int d1, double t1, const vector<int> &w1,
                       int h2, int d2, double t2, const vector<int> &w2) {
  Agent p1{"P1", h1, d1, t1, w1, true};
  Agent p2{"P2", h2, d2, t2, w2, true};
  return play_match(p1, p2);
}

// Runs the 5 lab experiment suites and writes results to output.txt
int main() {
  srand(time(NULL));
  FILE *f = fopen("output.txt", "w");
  if (!f) return 1;

  vector<int> dw(NUM_HEURISTICS, 1);

  // 1. Tournament Benchmark (H1 to H7)
  for (int i = 1; i <= NUM_HEURISTICS; i++) {
    for (int j = 1; j <= NUM_HEURISTICS; j++) {
      if (i == j) continue;
      MatchStats ms = play_match(i, 4, 0.0, dw, j, 4, 0.0, dw);
      fprintf(f, "TOURNAMENT p1=H%d p2=H%d p1_score=%d p2_score=%d diff=%d moves=%d p1_nodes=%lld p2_nodes=%lld\n",
              i, j, ms.p1_score, ms.p2_score, ms.diff, ms.moves, ms.p1_nodes, ms.p2_nodes);
    }
  }

  // 2. Strategic Weight Profiles
  struct NamedProfile { string name; vector<int> w; };
  vector<NamedProfile> profiles = {
    {"Uniform",          {1, 1, 1, 1, 1, 1, 1}},
    {"Storage_Focus",    {5, 1, 2, 2, 1, 2, 1}},
    {"Capture_Focus",    {2, 1, 2, 5, 1, 1, 1}},
    {"ExtraMove_Focus",  {2, 1, 5, 2, 1, 1, 1}},
    {"SideControl_Focus",{2, 4, 2, 2, 3, 1, 1}}
  };

  for (size_t p1 = 0; p1 < profiles.size(); p1++) {
    for (size_t p2 = 0; p2 < profiles.size(); p2++) {
      if (p1 == p2) continue;
      MatchStats ms = play_match(NUM_HEURISTICS, 4, 0.0, profiles[p1].w, NUM_HEURISTICS, 4, 0.0, profiles[p2].w);
      fprintf(f, "WEIGHTS p1=%s p2=%s p1_score=%d p2_score=%d diff=%d moves=%d p1_nodes=%lld p2_nodes=%lld\n",
              profiles[p1].name.c_str(), profiles[p2].name.c_str(),
              ms.p1_score, ms.p2_score, ms.diff, ms.moves, ms.p1_nodes, ms.p2_nodes);
    }
  }

  // 3. Search Depth Scaling
  for (int heur : {4, 6, NUM_HEURISTICS}) {
    for (int d : {2, 4, 6}) {
      MatchStats ms1 = play_match(heur, d, 0.0, dw, heur, 2, 0.0, dw);
      MatchStats ms2 = play_match(heur, 2, 0.0, dw, heur, d, 0.0, dw);
      fprintf(f, "DEPTH_SCALING heur=H%d p1_d=%d p2_d=2 p1_score=%d p2_score=%d diff=%d moves=%d p1_nodes=%lld p2_nodes=%lld\n",
              heur, d, ms1.p1_score, ms1.p2_score, ms1.diff, ms1.moves, ms1.p1_nodes, ms1.p2_nodes);
      fprintf(f, "DEPTH_SCALING heur=H%d p1_d=2 p2_d=%d p1_score=%d p2_score=%d diff=%d moves=%d p1_nodes=%lld p2_nodes=%lld\n",
              heur, d, ms2.p1_score, ms2.p2_score, ms2.diff, ms2.moves, ms2.p1_nodes, ms2.p2_nodes);
    }
  }

  // 4. Move Ordering Efficiency
  for (int d : {2, 4, 6}) {
    Agent p1_ord{"P1", NUM_HEURISTICS, d, 0.0, dw, true};
    Agent p2_ord{"P2", NUM_HEURISTICS, d, 0.0, dw, true};
    MatchStats ms_ord = play_match(p1_ord, p2_ord);

    Agent p1_unord{"P1", NUM_HEURISTICS, d, 0.0, dw, false};
    Agent p2_unord{"P2", NUM_HEURISTICS, d, 0.0, dw, false};
    MatchStats ms_unord = play_match(p1_unord, p2_unord);

    long long nodes_ord = ms_ord.p1_nodes + ms_ord.p2_nodes;
    long long nodes_unord = ms_unord.p1_nodes + ms_unord.p2_nodes;

    fprintf(f, "PRUNING_MATCH depth=%d nodes_ordered=%lld nodes_unordered=%lld cutoff_gain_pct=%.1f\n",
            d, nodes_ord, nodes_unord,
            nodes_unord > 0 ? (100.0 * (nodes_unord - nodes_ord) / nodes_unord) : 0.0);
  }

  // 5. IDS vs Fixed Depth DLS
  for (int h = 1; h <= NUM_HEURISTICS; h++) {
    MatchStats ms = play_match(h, 0, 0.05, dw, h, 4, 0.0, dw);
    fprintf(f, "IDS_VS_DLS heur=H%d time_limit=0.05 p1_max_depth=%d dls_depth=4 p1_score=%d p2_score=%d diff=%d moves=%d p1_nodes=%lld p2_nodes=%lld\n",
            h, ms.p1_max_depth, ms.p1_score, ms.p2_score, ms.diff, ms.moves, ms.p1_nodes, ms.p2_nodes);
  }

  fclose(f);
  return 0;
}