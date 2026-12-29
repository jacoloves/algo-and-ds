#include <deque>
#include <iostream>
#include <vector>
using namespace std;

int main() {
  int K;
  cin >> K;

  const int INF = 1 << 30;
  vector<int> dist(K, INF);
  deque<int> que;

  int start = 1 % K;
  dist[start] = 1;
  que.push_back(start);

  while (!que.empty()) {
    int r = que.front();
    que.pop_front();

    int ten = (r * 10) % K;
    if (dist[r] < dist[ten]) {
      dist[ten] = dist[r];
      que.push_front(ten);
    }

    int plus = (r + 1) % K;
    if (dist[r] + 1 < dist[plus]) {
      dist[plus] = dist[r] + 1;
      que.push_back(plus);
    }
  }

  cout << dist[0] << endl;
  return 0;
}
