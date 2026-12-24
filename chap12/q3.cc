#include <iostream>
#include <queue>
#include <vector>
using namespace std;

int main() {
  int N, K;
  cin >> N >> K;

  priority_queue<long, long> small;

  for (int i = 0; i < N; ++i) {
    long long a;
    cin >> a;

    small.push(a);

    if ((int)small.size() > K)
      small.pop()

              if ((int)small.size() == K) cout
          << small.top() << "\n";
  }

  return 0;
}
