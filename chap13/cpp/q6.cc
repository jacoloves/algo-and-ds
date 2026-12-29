#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;
using Graph = vector<vector<int>>;

enum Color { WHITE, GRAY, BLACK };

vector<Color> color;
vector<int> path;
vector<int> cycle;

bool dfs(const Graph &G, int v) {
  color[v] = GRAY;
  path.push_back(v);

  for (auto next_v : G[v]) {
    if (color[next_v] == GRAY) {
      auto it = find(path.begin(), path.end(), next_v);
      cycle.assign(it, path.end());
      cycle.push_back(next_v);
      return true;
    }

    if (color[next_v] == WHITE && dfs(G, next_v))
      return true;
  }

  color[v] = BLACK;
  path.pop_back();
  return false;
}

int main() {
  int N, M;
  cin >> N >> M;

  Graph G(N);
  for (int i = 0; i < M; ++i) {
    int a, b;
    cin >> a >> b;
    G[a].push_back(b);
  }

  color.assign(N, WHITE);

  for (int v = 0; v < N; ++v) {
    if (color[v] != WHITE)
      continue;
    if (dfs(G, v))
      break;
  }

  if (cycle.empty()) {
    cout << "No" << endl;
    return 0;
  }

  cout << "Yes" << endl;
  for (int i = 0; i < (int)cycle.size(); ++i) {
    if (i > 0)
      cout << " -> ";
    cout << cycle[i];
  }
  cout << endl;
  return 0;
}
