int main() {
  int x = 5;
  number n = x + 1;
  if (x > 0) {
    char c = 'A';
    print_char(c);
  } else {
    int y = x - 1;
    print_int(y);
  }
  while (x > 0) {
    int step = 1;
    x = x - step;
  }
  return 0;
}
