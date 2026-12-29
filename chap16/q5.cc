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

  const int di[4] = {-1, 1, 0, 0};
  const int dj[4] = {0, 0, -1, 1};

  int free_cells = 0;
  for (int i = 0; i < H; ++i) {
    for (int j = 0; j < W; ++j) {
      if (board[i][j] != '.')
        continue;

      ++free_cells;
      int v = i * W + j;

      if ((i + j) % 2 == 1) {
        add_edge(G, v, t);
        continue;
      }

      add_edge(G, s, v);
      for (int d = 0; d < 4; ++d) {
        int ni = i + di[d], nj = j + dj[d];
        if (ni < 0 || ni >= H || nj < 0 || nj >= W)
          continue;
        if (board[ni][nj] == '.')
          add_edge(G, v, ni * W + nj);
      }
    }
  }

  int mathing = 0;
  while (true) {
    vector<bool> seen(H * W + 2, false);
    if (!dfs(G, seen, s, t))
      break;
    ++mathing;
  }

  cout << free_cells - mathing << endl;
  return 0;
}
