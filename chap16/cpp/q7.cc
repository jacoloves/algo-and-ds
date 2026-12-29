#include <iostream>
#include <string>
#include <vector>
using namespace std;

struct Edge {
  int to, rev, cap;
};

using Graph = vector<vector<Edge>>;

void add_edge(Graph &G, int u, int v) {
  int iu = G[u].size();
  int iv = G[v].size();
  G[u].push_back({v, iv, 1});
  G[v].push_back({u, iu, 0});
}

bool dfs(Graph &G, vector<bool> &seen, int v, int t) {
  if (v == t)
    return true;

  seen[v] = true;
  for (auto &e : G[v]) {
    if (seen[e.to] || e.cap == 0)
      continue;

    if (dfs(G, seen, e.to, t)) {
      --e.cap;
      ++G[e.to][e.rev].cap;
      return true;
    }
  }
  return false;
}

int main() {
  int H, W;
  cin >> H >> W;

  vector<string> board(H);
  for (int i = 0; i < H; ++i)
    cin >> board[i];

  const int s = H * W, t = H * W + 1;
  Graph G(H * W + 2);

  for (int i = 0; i < H; ++i) {
    for (int j = 0; j < W; ++j) {
      if (board[i][j] != '#')
        continue;

      int v = i * W + j;

      if (j > 0 && board[i][j - 1] == '#')
        add_edge(G, v, v - 1);
      else
        add_edge(G, v, t);

      if (i > 0 && board[i - 1][j] == '#')
        add_edge(G, v - W, v);
      else
        add_edge(G, s, v);
    }
  }

  int flow = 0;
  while (true) {
    vector<bool> seen(H * W + 2, false);
    if (!dfs(G, seen, s, t))
      break;
    ++flow;
  }

  cout << flow << endl;
  return 0;
}
