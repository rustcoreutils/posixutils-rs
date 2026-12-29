int printf(const char *, ...);
typedef struct { int base, step; } Range;

int score(Range r, int n)
{
    return n > 0 ? r.base + r.step * n : r.base;
}

int main(void)
{
    Range r = { BASE, -3 };
    int total = 0;
    for (int i = -1; i < 4; i++)
        total += score(r, i);
    printf("total=%d\n", total);
    return total != 37;
}
