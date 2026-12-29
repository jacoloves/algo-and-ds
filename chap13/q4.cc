#include <iostream>
#include <queue>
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
  for (int h = 0; h < H; ++h)
    cin >> maze[h];

  int sh = 0, sw = 0, gh = 0, gw = 0;
  for (int h = 0; h < H; ++h) {
    for (int w = 0; w < W; ++w) {
      if (maze[h][w] == 'S') {
        sh = h;
        sw = w;
      }
      if (maze[h][w] == 'G') {
        gh = h;
        gw = w;
      }
    }
  }

  vector<vector<int>> dist(H, vector<int>(W, -1));
  queue<pair<int, int>> que;

  dist[sh][sw] = 0;
  que.push({sh, sw});

  while (!que.empty()) {
    auto [h, w] = que.front();
    que.pop();

    for (int d = 0; d < 4; ++d) {
      int nh = h + DH[d];
      int nw = w + DW[d];

      if (nh < 0 || nh >= H || nw < 0 || nw >= W)
        continue;
      if (maze[nh][nw] == '#')
        continue;
      if (dist[nh][nw] != -1)
        continue;

      dist[nh][nw] = dist[h][w] + 1;
      que.push({nh, nw});
    }
  }

  cout << dist[gh][gw] << endl;
  if (dist[gh][gw] == -1)
    return 0;

  int h = gh, w = gw;
  while (dist[h][w] > 0) {
    for (int d = 0; d < 4; ++d) {
      int ph = h + DH[d];
      int pw = w + DW[d];

      if (ph < 0 || ph >= H || pw < 0 || pw >= W)
        continue;
      if (dist[ph][pw] != dist[h][w] - 1)
        continue;

      h = ph;
      w = pw;
      break;
    }

    if (maze[h][w] != 'S')
      maze[h][w] = '*';
  }

  for (const auto &row : maze)
    cout << row << endl;
  return 0;
}
