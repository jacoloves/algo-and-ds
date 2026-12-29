#include <deque>
#include <iostream>
#include <string>
#include <utility>
#include <vector>
using namespace std;

const int DH[4] = {-1, 1, 0, 0};
const int DW[4] = {0, 0, -1, 1};

int main() {
  int H, W;
  cin >> H >> W;

  vector<string> maze(H);
  for (auto &row : maze)
    cin >> row;

  int sh = 0, sw = 0, gh = 0, gw = 0;
  for (int h = 0; h < H; ++h) {
    for (int w = 0; w < W; ++w) {
      if (maze[h][w] == 's') {
        sh = h;
        sw = w;
      }
      if (maze[h][w] == 'g') {
        gh = h;
        gw = w;
      }
    }
  }

  const int INF = 1 << 30;
  vector<vector<int>> dist(H, vector<int>(W, INF));
  deque<pair<int, int>> que;

  dist[sh][sw] = 0;
  que.push_back({sh, sw});

  while (!que.empty()) {
    auto [h, w] = que.front();
    que.pop_front();

    for (int d = 0; d < 4; ++d) {
      int nh = h + DH[d];
      int nw = w + DW[d];

      if (nh < 0 || nh >= H || nw < 0 || nw >= W)
        continue;

      int cost = (maze[nh][nw] == '#') ? 1 : 0;
      int nd = dist[h][w] + cost;

      if (nd >= dist[nh][nw])
        continue;
      dist[nh][nw] = nd;

      if (cost == 0)
        que.push_front({nh, nw});
      else
        que.push_back({nh, nw});
    }
  }

  cout << dist[gh][gw] << endl;
  return 0;
}
