#include <exception>
#include <iostream>
#include <sstream>
#include <stack>
#include <string>
using namespace std;

int main() {
  string line;
  getline(cin, line);
  istringstream iss(line);

  stack<long long> st;
  string token;
  while (iss >> token) {
    if (token == "+" || token == "-" || token == "*" || token == "/") {
      if (st.size() < 2) {
        cout << "error: 演算子 " << token << " の前に数値が2つ必要です。"
             << endl;
        return 1;
      }
      long long b = st.top();
      st.pop();
      long long a = st.top();
      st.pop();

      if (token == "/" && b == 0) {
        cout << "error: 0 で割ろうとしました。式の割る数を確認してください。"
             << endl;
        return 1;
      }

      if (token == "+")
        st.push(a + b);
      else if (token == "-")
        st.push(a - b);
      else if (token == "*")
        st.push(a * b);
      else
        st.push(a / b);
    } else {
      size_t used = 0;
      long long n = 0;
      try {
        n = stoll(token, &used);
      } catch (const exception &) {
        used = 0;
      }
      if (used != token.size()) {
        cout << "error: 数値でも演算子でもありません: " << token << endl;
        return 1;
      }
      st.push(n);
    }
  }

  if (st.size() != 1) {
    cout << "error: 式が不完全です。数値と演算子の数を確認してください。"
         << endl;
    return 1;
  }

  cout << st.top() << endl;
  return 0;
}
