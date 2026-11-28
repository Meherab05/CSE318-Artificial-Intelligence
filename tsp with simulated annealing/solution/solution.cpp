#include <fstream>
#include <iostream>
#include <vector>
#include <cmath>
#include <time.h>
using namespace std;

ifstream fin("in.txt");
ofstream fout("out.txt");

struct Tour {
  vector<int> cities;
  int cost = 0;
};

struct SAResult {
  Tour initial;
  Tour best;
  double initialTemp, coolingRate, time;
  int totalIter, acceptedMoves, worseAccepted;
};

int calculateTourCost(Tour t, const vector<vector<int>> &arr, int N) {
  int cost = 0;
  for (int k = 0; k < N; k++) {
    cost += arr[t.cities[k]][t.cities[k + 1]];
  }
  return cost;
}

void printTour(Tour t, ostream &out) {
  for (size_t i = 0; i < t.cities.size(); i++) {
    out << t.cities[i];
    if (i + 1 < t.cities.size()) out << " -> ";
  }
  out << endl;
}

Tour segMentReversal(Tour t, const vector<vector<int>> &arr, int N, int i, int j) {
  Tour neighbour = t;
  for (int k = i; k <= (i + j) / 2; k++) {
    swap(neighbour.cities[k], neighbour.cities[i + j - k]);
  }
  neighbour.cost = calculateTourCost(neighbour, arr, N);
  return neighbour;
}

Tour swapCities(Tour t, const vector<vector<int>> &arr, int N, int i, int j) {
  Tour neighbour = t;
  swap(neighbour.cities[i], neighbour.cities[j]);
  neighbour.cost = calculateTourCost(neighbour, arr, N);
  return neighbour;
}

Tour insertCity(Tour t, const vector<vector<int>> &arr, int N, int i, int j) {
  Tour neighbour = t;
  int city = neighbour.cities[i];
  neighbour.cities.erase(neighbour.cities.begin() + i);
  neighbour.cities.insert(neighbour.cities.begin() + j, city);
  neighbour.cost = calculateTourCost(neighbour, arr, N);
  return neighbour;
}

Tour generateNeighbor(Tour t, const vector<vector<int>> &arr, int N, int op = -1) {
  int i = rand() % (N - 1) + 1;
  int j = rand() % (N - 1) + 1;
  while (i == j)
    j = rand() % (N - 1) + 1;
  if (i > j)
    swap(i, j);

  if (op == -1) op = rand() % 3;
  if (op == 0)
    return segMentReversal(t, arr, N, i, j);
  else if (op == 1)
    return swapCities(t, arr, N, i, j);
  else
    return insertCity(t, arr, N, i, j);
}

Tour generateRandomTour(const vector<vector<int>> &arr, int N) {
  Tour result;
  for (int i = 0; i < N; i++)
    result.cities.push_back(i);
  for (int i = 1; i < N; i++) {
    int r = rand() % (N - 1) + 1;
    swap(result.cities[i], result.cities[r]);
  }
  result.cities.push_back(0);
  result.cost = calculateTourCost(result, arr, N);
  return result;
}

Tour greedyTSP(const vector<vector<int>> &arr, int N, int start = 0) {
  Tour result;
  vector<bool> visited(N, false);
  int current = start;
  visited[start] = true;
  result.cities.push_back(start);
  result.cost = 0;
  for (int i = 1; i < N; i++) {
    int minCost = INT_MAX;
    int next = 0;
    for (int j = 0; j < N; j++) {
      if (!visited[j] && minCost > arr[current][j]) {
        minCost = arr[current][j];
        next = j;
      }
    }
    visited[next] = true;
    result.cities.push_back(next);
    result.cost += minCost;
    current = next;
  }
  result.cost += arr[current][start];
  result.cities.push_back(start);
  return result;
}

SAResult simulatedAnnealing(Tour t, const vector<vector<int>> &arr, int N,
                            double initialTemp = 1000, double coolingRate = 0.995,
                            double minTemp = 0.001, int iterationsPerTemp = 100,
                            int maxIterations = 100000, int op = -1) {
  SAResult res;
  res.initial = t;
  res.initialTemp = initialTemp;
  res.coolingRate = coolingRate;
  res.acceptedMoves = 0;
  res.worseAccepted = 0;

  Tour current = t;
  Tour best = t;
  double temp = initialTemp;
  int iterTotal = 0;

  clock_t startTime = clock();
  while (temp > minTemp && iterTotal < maxIterations) {
    for (int iter = 0; iter < iterationsPerTemp && iterTotal < maxIterations; iter++) {
      iterTotal++;
      Tour neighbour = generateNeighbor(current, arr, N, op);
      if (neighbour.cost < current.cost) {
        current = neighbour;
        res.acceptedMoves++;
        if (current.cost < best.cost)
          best = current;
      } else {
        double delta = neighbour.cost - current.cost;
        double acceptanceProb = exp(-delta / temp);
        if (acceptanceProb >= (rand() / (double)RAND_MAX)) {
          current = neighbour;
          res.acceptedMoves++;
          res.worseAccepted++;
        }
      }
    }
    temp *= coolingRate;
  }
  clock_t endTime = clock();

  res.best = best;
  res.totalIter = iterTotal;
  res.time = (double)(endTime - startTime) / CLOCKS_PER_SEC;
  return res;
}

bool readInput(vector<vector<int>> &arr, int &N) {
  if (!fin.is_open()) {
    cout << "in.txt couldn't be opened" << endl;
    return false;
  }
  fin >> N;
  arr.assign(N, vector<int>(N));
  for (int i = 0; i < N; i++)
    for (int j = 0; j < N; j++)
      fin >> arr[i][j];
  return true;
}

void printSAResult(SAResult r, string name, ostream &out) {
  out << "Algorithm name: " << name << endl;
  out << "Initial temperature: " << r.initialTemp << endl;
  out << "Cooling rate: " << r.coolingRate << endl;
  out << "Number of iterations: " << r.totalIter << endl;
  out << "Initial solution: ";
  printTour(r.initial, out);
  out << "Initial solution cost: " << r.initial.cost << endl;
  out << "Best solution: ";
  printTour(r.best, out);
  out << "Best solution cost: " << r.best.cost << endl;
  out << "Number of accepted moves: " << r.acceptedMoves << endl;
  out << "Number of worse solutions accepted: " << r.worseAccepted << endl;
  out << "Time: " << r.time << " seconds" << endl;
  out << endl;
}

void printResults(Tour greedyResult, double greedyTime,
                  SAResult saRandom, SAResult saGreedy, ostream &out) {
  out << "Algorithm name: Greedy" << endl;
  out << "Tour: ";
  printTour(greedyResult, out);
  out << "Total Cost: " << greedyResult.cost << endl;
  out << "Time: " << greedyTime << " seconds" << endl;
  out << endl;

  printSAResult(saRandom, "Simulated Annealing with random initial tour", out);
  printSAResult(saGreedy, "Simulated Annealing with greedy initial tour", out);

  out << "---------- COMPARISON ----------" << endl;
  out << "Greedy Cost: " << greedyResult.cost << endl;
  out << "SA (Random Init) Best Cost: " << saRandom.best.cost << endl;
  out << "SA (Greedy Init) Best Cost: " << saGreedy.best.cost << endl;
  int bestCost = min({greedyResult.cost, saRandom.best.cost, saGreedy.best.cost});
  if (bestCost == greedyResult.cost && bestCost < saRandom.best.cost && bestCost < saGreedy.best.cost)
    out << "Greedy produced the best cost." << endl;
  else if (bestCost < greedyResult.cost)
    out << "Simulated Annealing produced the best cost." << endl;
  else
    out << "Multiple methods produced the same best cost." << endl;
  out << endl;
}

int main() {
  srand(time(0));

  int N;
  vector<vector<int>> arr;
  if (!readInput(arr, N)) return 0;
  if (!fout.is_open()) {
    cout << "out.txt couldn't be opened" << endl;
    return 0;
  }

  clock_t start = clock();
  Tour greedyResult = greedyTSP(arr, N);
  double greedyTime = (double)(clock() - start) / CLOCKS_PER_SEC;

  Tour randTour = generateRandomTour(arr, N);
  SAResult saRandom = simulatedAnnealing(randTour, arr, N);

  SAResult saGreedy = simulatedAnnealing(greedyResult, arr, N);

  printResults(greedyResult, greedyTime, saRandom, saGreedy, fout);
  printResults(greedyResult, greedyTime, saRandom, saGreedy, cout);

  fin.close();
  fout.close();

  ofstream report("report.txt");
  int sizes[] = {10, 20, 50, 100, 200};
  double temps[] = {100, 500, 1000, 5000, 10000};
  double rates[] = {0.90, 0.95, 0.99, 0.995, 0.999};

  report << "=== Experiment 1: Greedy vs SA ===" << endl;
  report << "N\tGreedy\tSA_Rand\tSA_Greedy\tG_Time\tSR_Time\tSG_Time" << endl;

  report << endl << "=== Experiment 2: Varying Temperature (Best Cost) ===" << endl;
  report << "N";
  for (int t = 0; t < 5; t++) report << "\tT0=" << temps[t];
  report << endl;

  report << endl << "=== Experiment 3: Varying Cooling Rate (Best Cost) ===" << endl;
  report << "N";
  for (int r = 0; r < 5; r++) report << "\ta=" << rates[r];
  report << endl;

  report << endl << "=== Experiment 4: Random vs Greedy Init ===" << endl;
  report << "N\tRand_Init\tRand_Best\tGreedy_Init\tGreedy_Best" << endl;

  string exp1 = "", exp2 = "", exp3 = "", exp4 = "", exp5 = "";

  for (int s = 0; s < 5; s++) {
    int n = sizes[s];
    vector<vector<int>> mat(n, vector<int>(n, 0));
    for (int i = 0; i < n; i++)
      for (int j = i + 1; j < n; j++) {
        mat[i][j] = rand() % 100 + 1;
        mat[j][i] = mat[i][j];
      }

    clock_t st = clock();
    Tour g = greedyTSP(mat, n);
    double gt = (double)(clock() - st) / CLOCKS_PER_SEC;
    Tour rt = generateRandomTour(mat, n);
    SAResult sr = simulatedAnnealing(rt, mat, n);
    SAResult sg = simulatedAnnealing(g, mat, n);
    exp1 += to_string(n) + "\t" + to_string(g.cost) + "\t" + to_string(sr.best.cost) + "\t" + to_string(sg.best.cost)
          + "\t" + to_string(gt) + "\t" + to_string(sr.time) + "\t" + to_string(sg.time) + "\n";

    string row2 = to_string(n);
    for (int t = 0; t < 5; t++) {
      SAResult r = simulatedAnnealing(g, mat, n, temps[t]);
      row2 += "\t" + to_string(r.best.cost);
    }
    exp2 += row2 + "\n";

    string row3 = to_string(n);
    for (int r = 0; r < 5; r++) {
      SAResult res = simulatedAnnealing(g, mat, n, 1000, rates[r]);
      row3 += "\t" + to_string(res.best.cost);
    }
    exp3 += row3 + "\n";

    SAResult saR = simulatedAnnealing(rt, mat, n);
    SAResult saG = simulatedAnnealing(g, mat, n);
    exp4 += to_string(n) + "\t" + to_string(saR.initial.cost) + "\t" + to_string(saR.best.cost)
          + "\t" + to_string(saG.initial.cost) + "\t" + to_string(saG.best.cost) + "\n";

    if (n == 50) {
      string ops[] = {"2-Opt Only", "Swap Only", "Insert Only", "Combined"};
      int opVals[] = {0, 1, 2, -1};
      for (int k = 0; k < 4; k++) {
        SAResult opRes = simulatedAnnealing(g, mat, n, 1000, 0.995, 0.001, 100, 100000, opVals[k]);
        exp5 += ops[k] + "\t" + to_string(opRes.best.cost) + "\t"
              + to_string(opRes.acceptedMoves) + "\t" + to_string(opRes.worseAccepted) + "\t"
              + to_string(opRes.time) + "\n";
      }
    }

    cout << "N=" << n << " all experiments done" << endl;
  }

  report.seekp(0);
  report << "=== Experiment 1: Greedy vs SA ===" << endl;
  report << "N\tGreedy\tSA_Rand\tSA_Greedy\tG_Time\tSR_Time\tSG_Time" << endl;
  report << exp1;
  report << endl << "=== Experiment 2: Varying Temperature (Best Cost) ===" << endl;
  report << "N";
  for (int t = 0; t < 5; t++) report << "\tT0=" << temps[t];
  report << endl << exp2;
  report << endl << "=== Experiment 3: Varying Cooling Rate (Best Cost) ===" << endl;
  report << "N";
  for (int r = 0; r < 5; r++) report << "\ta=" << rates[r];
  report << endl << exp3;
  report << endl << "=== Experiment 4: Random vs Greedy Init ===" << endl;
  report << "N\tRand_Init\tRand_Best\tGreedy_Init\tGreedy_Best" << endl;
  report << exp4;
  report << endl << "=== Experiment 5: Operator Isolation (N=50) ===" << endl;
  report << "Operator\tBest_Cost\tAccepted\tWorse_Accepted\tTime" << endl;
  report << exp5;

  report.close();
  return 0;
}