#include <algorithm>
#include <cstdlib>
#include <ctime>
#include <filesystem>
#include <fstream>
#include <iomanip>
#include <iostream>
#include <string>
#include <vector>

using namespace std;

const long long INF = 1e18;
const long long INF_LL = -INF;
const string DATASET_DIR = "graph_GRASP 2/set1/";
const string OUTPUT_FILE = "results.csv";

struct edge {
  int a, b;
  long long c;
};

struct AdjNode {
  int to;
  long long weight;
};

edge maximum_edge(const vector<edge> &edges) {
  edge max_edge = {-1, -1, -INF};
  for (const auto &e : edges) {
    if (e.c > max_edge.c) {
      max_edge = e;
    }
  }
  return max_edge;
}

long long cut_value(const vector<edge> &edges, const vector<bool> &inA) {
  long long value = 0;
  for (const auto &e : edges) {
    if (inA[e.a] != inA[e.b]) {
      value += e.c;
    }
  }
  return value;
}

int LocalSearch(const vector<vector<AdjNode>> &adj, vector<bool> &inA, int n) {
  vector<long long> delta(n, 0);

  for (int i = 0; i < n; i++) {
    long long sigmaA = 0, sigmaB = 0;
    for (const auto &neighbor : adj[i]) {
      if (inA[neighbor.to])
        sigmaA += neighbor.weight;
      else
        sigmaB += neighbor.weight;
    }
    delta[i] = inA[i] ? (sigmaA - sigmaB) : (sigmaB - sigmaA);
  }

  int iterations = 0;
  while (true) {
    long long best_delta = 0;
    int best_vertex = -1;

    for (int i = 0; i < n; i++) {
      if (delta[i] > best_delta) {
        best_delta = delta[i];
        best_vertex = i;
      }
    }

    if (best_delta <= 0)
      break;

    iterations++;
    bool old_inA_status = inA[best_vertex];
    inA[best_vertex] = !inA[best_vertex];

    for (const auto &neighbor : adj[best_vertex]) {
      int u = neighbor.to;
      if (inA[u] == old_inA_status) {
        delta[u] -= 2 * neighbor.weight;
      } else {
        delta[u] += 2 * neighbor.weight;
      }
    }
    delta[best_vertex] = -best_delta;
  }
  return iterations;
}

void semigreedyMaxCut(const vector<edge> &edges, int n,
                      const vector<vector<AdjNode>> &adj, vector<bool> &inA,
                      double alpha = 0.5) {
  fill(inA.begin(), inA.end(), false);

  edge max_edge = maximum_edge(edges);
  inA[max_edge.a] = true;
  inA[max_edge.b] = false;

  vector<long long> sigmaX(n, 0), sigmaY(n, 0);
  for (const auto &neighbor : adj[max_edge.a])
    sigmaX[neighbor.to] += neighbor.weight;
  for (const auto &neighbor : adj[max_edge.b])
    sigmaY[neighbor.to] += neighbor.weight;

  vector<int> unassigned;
  unassigned.reserve(n);
  for (int i = 0; i < n; i++) {
    if (i != max_edge.a && i != max_edge.b) {
      unassigned.push_back(i);
    }
  }

  vector<int> candidate_indices;
  candidate_indices.reserve(n);

  while (!unassigned.empty()) {
    long long wmin = INF, wmax = -INF;

    for (int i : unassigned) {
      wmin = min(wmin, min(sigmaX[i], sigmaY[i]));
      wmax = max(wmax, max(sigmaX[i], sigmaY[i]));
    }

    double mu = wmin + alpha * (wmax - wmin);
    candidate_indices.clear();

    for (size_t i = 0; i < unassigned.size(); i++) {
      int u = unassigned[i];
      if (max(sigmaX[u], sigmaY[u]) >= mu) {
        candidate_indices.push_back(i);
      }
    }

    int idx = rand() % candidate_indices.size();
    int unassigned_pos = candidate_indices[idx];
    int selected = unassigned[unassigned_pos];

    if (sigmaY[selected] > sigmaX[selected]) {
      inA[selected] = true;
    } else {
      inA[selected] = false;
    }

    unassigned[unassigned_pos] = unassigned.back();
    unassigned.pop_back();

    for (const auto &neighbor : adj[selected]) {
      int u = neighbor.to;
      if (inA[selected])
        sigmaX[u] += neighbor.weight;
      else
        sigmaY[u] += neighbor.weight;
    }
  }
}

void greedyMaxCut(const vector<edge> &edges, int n,
                  const vector<vector<AdjNode>> &adj, vector<bool> &inA) {
  fill(inA.begin(), inA.end(), false);
  vector<bool> assigned(n, false);

  edge max_edge = maximum_edge(edges);
  inA[max_edge.a] = true;
  assigned[max_edge.a] = true;
  inA[max_edge.b] = false;
  assigned[max_edge.b] = true;

  vector<long long> sigmaX(n, 0), sigmaY(n, 0);
  for (const auto &neighbor : adj[max_edge.a])
    sigmaX[neighbor.to] += neighbor.weight;
  for (const auto &neighbor : adj[max_edge.b])
    sigmaY[neighbor.to] += neighbor.weight;

  for (int i = 0; i < n; i++) {
    if (!assigned[i]) {
      if (sigmaY[i] > sigmaX[i]) {
        inA[i] = true;
      } else {
        inA[i] = false;
      }
      assigned[i] = true;

      for (const auto &neighbor : adj[i]) {
        int u = neighbor.to;
        if (!assigned[u]) {
          if (inA[i])
            sigmaX[u] += neighbor.weight;
          else
            sigmaY[u] += neighbor.weight;
        }
      }
    }
  }
}

double randomMaxCut(int n, const vector<edge> &edges) {
  int repeat = n;
  long long total_value = 0;
  vector<bool> inA(n);
  for (int i = 0; i < repeat; i++) {
    for (int j = 0; j < n; j++) {
      inA[j] = (rand() % 2 == 0);
    }
    total_value += cut_value(edges, inA);
  }
  return (double)total_value / repeat;
}

void graspMaxCut(const vector<edge> &edges, int n,
                 const vector<vector<AdjNode>> &adj, vector<bool> &bestA,
                 double alpha = 0.5, int maxiter = 50,
                 const string &conv_file = "", const string &header = "") {
  long long best_value = INF_LL;
  vector<bool> inA(n);

  ofstream fout;
  if (!conv_file.empty()) {
    fout.open(conv_file);
    if (!header.empty()) {
      fout << "# " << header << "\n";
    }
  }

  for (int i = 0; i < maxiter; i++) {
    semigreedyMaxCut(edges, n, adj, inA, alpha);
    LocalSearch(adj, inA, n);
    long long value = cut_value(edges, inA);
    if (i == 0 || value > best_value) {
      best_value = value;
      bestA = inA;
    }
    if (fout.is_open()) {
      fout << (i + 1) << " " << best_value << "\n";
    }
  }
  if (fout.is_open()) {
    fout.close();
  }
}

string get_known_best(const string &problem_name) {
  if (problem_name == "G1")
    return "12078";
  if (problem_name == "G2")
    return "12084";
  if (problem_name == "G3")
    return "12077";
  if (problem_name == "G11")
    return "627";
  if (problem_name == "G12")
    return "621";
  if (problem_name == "G13")
    return "645";
  if (problem_name == "G14")
    return "3187";
  if (problem_name == "G15")
    return "3169";
  if (problem_name == "G16")
    return "3172";
  if (problem_name == "G22")
    return "14123";
  if (problem_name == "G23")
    return "14129";
  if (problem_name == "G24")
    return "14131";
  if (problem_name == "G32")
    return "1560";
  if (problem_name == "G33")
    return "1537";
  if (problem_name == "G34")
    return "1541";
  if (problem_name == "G35")
    return "8000";
  if (problem_name == "G36")
    return "7996";
  if (problem_name == "G37")
    return "8009";
  if (problem_name == "G43")
    return "7027";
  if (problem_name == "G44")
    return "7022";
  if (problem_name == "G45")
    return "7020";
  if (problem_name == "G48")
    return "6000";
  if (problem_name == "G49")
    return "6000";
  if (problem_name == "G50")
    return "5988";
  return "";
}

int main() {
  ios_base::sync_with_stdio(false);
  cin.tie(NULL);
  srand(time(0));

  ofstream out(OUTPUT_FILE);

  out << "Problem Name,|V| or n,|E| or m,Simple Randomized,Simple "
         "Greedy,Semi-greedy-1 (a=0.0),Semi-greedy-1 (a=0.5),Semi-greedy-1 "
         "(a=0.7),Semi-greedy-1 (a=1.0),Semi-greedy-1 (Average),Simple local "
         "No. of iterations,Simple local Average value,GRASP-1 No. of "
         "iterations,GRASP-1 Best value,Known best solution or upper bound\n";

  vector<string> files;
  for (const auto &entry : std::filesystem::directory_iterator(DATASET_DIR)) {
    if (entry.is_regular_file()) {
      string ext = entry.path().extension().string();
      if (ext == ".rud" || ext == ".txt") {
        files.push_back(entry.path().filename().string());
      }
    }
  }

  sort(files.begin(), files.end(), [](const string &a, const string &b) {
    auto extract_num = [](const string &s) {
      string num = "";
      for (char c : s)
        if (isdigit(c))
          num += c;
      return num.empty() ? 0 : stoi(num);
    };
    return extract_num(a) < extract_num(b);
  });

  string min_nodes_file = "";
  string max_edges_file = "";
  int min_nodes = 2e9;
  int max_edges = -1;

  for (const auto &file : files) {
    ifstream fin(DATASET_DIR + file);
    if (fin.is_open()) {
      int n, m;
      fin >> n >> m;
      if (n < min_nodes) {
        min_nodes = n;
        min_nodes_file = file;
      }
      if (m > max_edges) {
        max_edges = m;
        max_edges_file = file;
      }
      fin.close();
    }
  }

  for (size_t g = 0; g < files.size(); g++) {
    string filename = DATASET_DIR + files[g];
    ifstream fin(filename);
    if (!fin.is_open()) {
      cerr << "FILE NOT FOUND: " << files[g] << endl;
      continue;
    }
    int n, m;
    fin >> n >> m;

    vector<vector<AdjNode>> adj(n);
    vector<edge> edges;
    for (int i = 0; i < m; i++) {
      int a, b;
      long long c;
      fin >> a >> b >> c;
      adj[a - 1].push_back({b - 1, c});
      adj[b - 1].push_back({a - 1, c});
      edges.push_back({a - 1, b - 1, c});
    }
    fin.close();

    vector<bool> inA(n);

    double sum_rand = 0;
    for (int r = 0; r < 10; r++) {
      sum_rand += randomMaxCut(n, edges);
    }
    double rand_avg = sum_rand / 10.0;

    greedyMaxCut(edges, n, adj, inA);
    long long greedy_val = cut_value(edges, inA);

    double sum_sg00 = 0;
    for (int r = 0; r < 15; r++) {
      vector<bool> inA_sg(n);
      semigreedyMaxCut(edges, n, adj, inA_sg, 0.0);
      sum_sg00 += cut_value(edges, inA_sg);
    }
    double sg00_avg = sum_sg00 / 15.0;

    double sum_sg05 = 0;
    for (int r = 0; r < 15; r++) {
      vector<bool> inA_sg(n);
      semigreedyMaxCut(edges, n, adj, inA_sg, 0.5);
      sum_sg05 += cut_value(edges, inA_sg);
    }
    double sg05_avg = sum_sg05 / 15.0;

    double sum_sg07 = 0;
    for (int r = 0; r < 15; r++) {
      vector<bool> inA_sg(n);
      semigreedyMaxCut(edges, n, adj, inA_sg, 0.7);
      sum_sg07 += cut_value(edges, inA_sg);
    }
    double sg07_avg = sum_sg07 / 15.0;

    double sum_sg10 = 0;
    for (int r = 0; r < 15; r++) {
      vector<bool> inA_sg(n);
      semigreedyMaxCut(edges, n, adj, inA_sg, 1.0);
      sum_sg10 += cut_value(edges, inA_sg);
    }
    double sg10_avg = sum_sg10 / 15.0;

    double sg_average = (sg00_avg + sg05_avg + sg07_avg + sg10_avg) / 4.0;

    double sum_ls = 0;
    double sum_ls_iters = 0;
    for (int r = 0; r < 15; r++) {
      vector<bool> inA_ls(n);
      for (int j = 0; j < n; j++) {
        inA_ls[j] = (rand() % 2 == 0);
      }
      int iters = LocalSearch(adj, inA_ls, n);
      sum_ls_iters += iters;
      sum_ls += cut_value(edges, inA_ls);
    }
    double ls_avg = sum_ls / 15.0;
    double ls_iter_avg = sum_ls_iters / 15.0;

    string label = files[g];
    label = label.substr(0, label.find_last_of('.'));
    transform(label.begin(), label.end(), label.begin(), ::toupper);

    string conv_file = "";
    string header = "";
    if (files[g] == min_nodes_file) {
      conv_file = "convergence_min_nodes.txt";
      header = label + " (Min Nodes, n=" + to_string(n) + ")";
    }
    if (files[g] == max_edges_file) {
      conv_file = "convergence_max_edges.txt";
      header = label + " (Max Edges, m=" + to_string(m) + ")";
    }

    graspMaxCut(edges, n, adj, inA, 0.5, 50, conv_file, header);
    long long grasp_val = cut_value(edges, inA);

    out << label << "," << n << "," << m << "," << fixed << setprecision(2)
        << rand_avg << "," << greedy_val << "," << sg00_avg << "," << sg05_avg
        << "," << sg07_avg << "," << sg10_avg << "," << sg_average << ","
        << ls_iter_avg << "," << ls_avg << "," << 50 << "," << grasp_val << ","
        << get_known_best(label) << "\n";

    cerr << "Done: " << label << endl;
  }

  out.close();
  return 0;
}