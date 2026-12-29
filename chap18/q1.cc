#include <iostream>
#include <vector>
using namespace std;
using Graph = vector<vector<int>>;

bool dfs(const Graph &G, int v, int p, int &count) {
  bool child_chosen = false;

  for (auto ch : G[v]) {
    if (ch == p)
      continue;
    if (dfs(G, ch, v, count))
      child_chosen = true;
  }

  if (child_chosen)
    return false;

  ++count;
  return true;
}

int main() {
  int N;
  cin >> N;

  Graph G(N);
  for (int i = 0; i < N - 1; ++i) {
    int a, b;
    cin >> a >> b;
    G[a].push_back(b);
    G[b].push_back(a);
  }

  int count = 0;
  dfs(G, 0, -1, count);

  cout << count << endl;
  return 0;
}
