#include <iostream>
#include <vector>
using namespace std;
using Graph = vector<vector<int>>;

vector<bool> seen;

void dfs(const Graph &G, int v) {
  seen[v] = true;

  for (auto next_v : G[v]) {
    if (seen[next_v])
      continue;

    dfs(G, next_v);
  }
}

int main() {
  int N, M;
  cin >> N >> M;

  Graph G(N);
  for (int i = 0; i < M; ++i) {
    int a, b;
    cin >> a >> b;
    G[a].push_back(b);
    G[b].push_back(a);
  }

  seen.assign(N, false);

  int count = 0;
  for (int v = 0; v < N; ++v) {
    if (seen[v])
      continue;

    ++count;
    dfs(G, v);
  }

  cout << count << endl;
  return 0;
}
