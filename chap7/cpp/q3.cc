#include <algorithm>
#include <iostream>
#include <utility>
#include <vector>
using namespace std;

int main() {
  int N;
  cin >> N;
  vector<pair<long long, long long>> jobs(N);
  for (int i = 0; i < N; i++)
    cin >> jobs[i].second >> jobs[i].first;

  sort(jobs.begin(), jobs.end());

  long long now = 0;
  bool ok = true;
  for (int i = 0; i < N; i++) {
    now += jobs[i].second;
    if (now > jobs[i].first) {
      ok = false;
      break;
    }
  }

  cout << (ok ? "Yes" : "No") << endl;
  return 0;
}
