#define _CRT_SECURE_NO_WARNINGS
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define MAX_WORDS 8
#define MAX_WORD_LEN 32
#define MAX_LETTERS 10
#define MAX_LINE 256

typedef struct {
    char addends[MAX_WORDS][MAX_WORD_LEN];
    int  num_addends;
    char result[MAX_WORD_LEN];

    char letters[MAX_LETTERS];
    int  num_letters;
    int  letter_idx[256];

    int  is_leading[MAX_LETTERS];
    long long coeff[MAX_LETTERS];

    int  num_cols;
    int  col_addends[MAX_WORD_LEN][MAX_WORDS];
    int  col_num_addends[MAX_WORD_LEN];
    int  col_result[MAX_WORD_LEN];
} Rebus;

int digits[MAX_LETTERS];
int used[10];
long long pow10[MAX_WORD_LEN];

clock_t program_start;
int     timer_started = 0;

void start_timer_once(void) {
    if (!timer_started) {
        program_start = clock();
        timer_started = 1;
    }
}

int is_letter_char(char c) { return c >= 'A' && c <= 'Z'; }

int is_space_char(char c) {
    return c == ' ' || c == '\t' || c == '\n' ||
        c == '\r' || c == '\f' || c == '\v';
}

void init_pow10(void) {
    pow10[0] = 1;
    for (int i = 1; i < MAX_WORD_LEN; i++)
        pow10[i] = pow10[i - 1] * 10;
}

long long llabs_ll(long long v) { return v < 0 ? -v : v; }

int parse_rebus(const char* line, Rebus* rebus) {
    memset(rebus, 0, sizeof(*rebus));

    char buf[MAX_LINE];
    strncpy(buf, line, MAX_LINE - 1);
    buf[MAX_LINE - 1] = '\0';

    size_t len = strlen(buf);
    while (len > 0 && (buf[len - 1] == '\n' || buf[len - 1] == '\r' || buf[len - 1] == ' '))
        buf[--len] = '\0';

    char* eq = strchr(buf, '=');
    if (!eq) return 0;
    *eq = '\0';
    char* result = eq + 1;

    char* token = strtok(buf, "+");
    while (token) {
        while (*token == ' ') token++;
        char* end = token + strlen(token) - 1;
        while (end > token && *end == ' ') { *end = '\0'; end--; }

        if (strlen(token) == 0 || strlen(token) >= MAX_WORD_LEN) return 0;
        strcpy(rebus->addends[rebus->num_addends++], token);
        if (rebus->num_addends >= MAX_WORDS) return 0;
        token = strtok(NULL, "+");
    }

    while (*result == ' ') result++;
    char* rend = result + strlen(result) - 1;
    while (rend > result && *rend == ' ') { *rend = '\0'; rend--; }
    if (strlen(result) == 0 || strlen(result) >= MAX_WORD_LEN) return 0;
    strcpy(rebus->result, result);

    if (rebus->num_addends < 2) return 0;

    for (int i = 0; i < 256; i++) rebus->letter_idx[i] = -1;

    for (int i = 0; i < rebus->num_addends; i++)
        for (char* c = rebus->addends[i]; *c; c++)
            if (is_letter_char(*c) && rebus->letter_idx[(unsigned char)*c] < 0) {
                if (rebus->num_letters >= MAX_LETTERS) return 0;
                rebus->letter_idx[(unsigned char)*c] = rebus->num_letters;
                rebus->letters[rebus->num_letters++] = *c;
            }

    for (char* c = rebus->result; *c; c++)
        if (is_letter_char(*c) && rebus->letter_idx[(unsigned char)*c] < 0) {
            if (rebus->num_letters >= MAX_LETTERS) return 0;
            rebus->letter_idx[(unsigned char)*c] = rebus->num_letters;
            rebus->letters[rebus->num_letters++] = *c;
        }

    long long coeff_tmp[MAX_LETTERS] = { 0 };
    for (int i = 0; i < rebus->num_addends; i++) {
        const char* w = rebus->addends[i];
        int wlen = (int)strlen(w);
        for (int p = 0; p < wlen; p++) {
            char ch = w[wlen - 1 - p];
            int L = rebus->letter_idx[(unsigned char)ch];
            coeff_tmp[L] += pow10[p];
        }
    }
    {
        const char* w = rebus->result;
        int wlen = (int)strlen(w);
        for (int p = 0; p < wlen; p++) {
            char ch = w[wlen - 1 - p];
            int L = rebus->letter_idx[(unsigned char)ch];
            coeff_tmp[L] -= pow10[p];
        }
    }

    memset(rebus->is_leading, 0, sizeof(rebus->is_leading));
    for (int i = 0; i < rebus->num_addends; i++) {
        const char* w = rebus->addends[i];
        if (strlen(w) > 1) {
            int L = rebus->letter_idx[(unsigned char)w[0]];
            rebus->is_leading[L] = 1;
        }
    }
    if (strlen(rebus->result) > 1) {
        int L = rebus->letter_idx[(unsigned char)rebus->result[0]];
        rebus->is_leading[L] = 1;
    }

    for (int i = 0; i < rebus->num_letters; i++) {
        for (int j = i + 1; j < rebus->num_letters; j++) {
            if (llabs_ll(coeff_tmp[i]) < llabs_ll(coeff_tmp[j])) {
                char tc = rebus->letters[i];
                rebus->letters[i] = rebus->letters[j];
                rebus->letters[j] = tc;

                long long tb = coeff_tmp[i];
                coeff_tmp[i] = coeff_tmp[j];
                coeff_tmp[j] = tb;

                int tl = rebus->is_leading[i];
                rebus->is_leading[i] = rebus->is_leading[j];
                rebus->is_leading[j] = tl;
            }
        }
    }
    for (int i = 0; i < rebus->num_letters; i++)
        rebus->coeff[i] = coeff_tmp[i];

    for (int i = 0; i < 256; i++) rebus->letter_idx[i] = -1;
    for (int i = 0; i < rebus->num_letters; i++)
        rebus->letter_idx[(unsigned char)rebus->letters[i]] = i;

    int rlen = (int)strlen(rebus->result);
    int max_len = rlen;
    for (int i = 0; i < rebus->num_addends; i++) {
        int wlen = (int)strlen(rebus->addends[i]);
        if (wlen > max_len) max_len = wlen;
    }
    rebus->num_cols = max_len;

    for (int c = 0; c < max_len; c++) {
        rebus->col_num_addends[c] = 0;
        rebus->col_result[c] = -1;
    }

    for (int i = 0; i < rebus->num_addends; i++) {
        int wlen = (int)strlen(rebus->addends[i]);
        for (int p = 0; p < wlen; p++) {
            char ch = rebus->addends[i][wlen - 1 - p];
            int L = rebus->letter_idx[(unsigned char)ch];
            rebus->col_addends[p][rebus->col_num_addends[p]++] = L;
        }
    }

    for (int p = 0; p < rlen; p++) {
        char ch = rebus->result[rlen - 1 - p];
        rebus->col_result[p] = rebus->letter_idx[(unsigned char)ch];
    }

    return 1;
}

int is_feasible(const Rebus* r) {
    long long sum = 0;
    long long min_rem = 0, max_rem = 0;

    for (int i = 0; i < r->num_letters; i++) {
        if (digits[i] >= 0) {
            sum += r->coeff[i] * (long long)digits[i];
        }
        else {
            long long c = r->coeff[i];
            long long a = c * 0;
            long long b = c * 9;
            if (a > b) { long long t = a; a = b; b = t; }
            min_rem += a;
            max_rem += b;
        }
    }
    return !(sum + min_rem > 0 || sum + max_rem < 0);
}

int solve_column(const Rebus* r, int col, int carry);

int try_assign_column(const Rebus* r, int col, int carry,
    const int* list, int n, int idx) {
    if (idx == n) {
        int sum = carry;
        for (int k = 0; k < r->col_num_addends[col]; k++)
            sum += digits[r->col_addends[col][k]];

        int res = sum % 10;
        int new_carry = sum / 10;

        int rl = r->col_result[col];

        if (rl < 0) {
            if (res != 0) return 0;
            return solve_column(r, col + 1, new_carry);
        }
        if (digits[rl] >= 0) {
            if (digits[rl] != res) return 0;
            return solve_column(r, col + 1, new_carry);
        }
        if (used[res]) return 0;
        if (res == 0 && r->is_leading[rl]) return 0;

        digits[rl] = res;
        used[res] = 1;
        if (solve_column(r, col + 1, new_carry)) return 1;
        used[res] = 0;
        digits[rl] = -1;
        return 0;
    }

    int L = list[idx];
    for (int d = 0; d <= 9; d++) {
        if (used[d]) continue;
        if (d == 0 && r->is_leading[L]) continue;

        digits[L] = d;
        used[d] = 1;

        if (is_feasible(r) &&
            try_assign_column(r, col, carry, list, n, idx + 1))
            return 1;

        used[d] = 0;
        digits[L] = -1;
    }
    return 0;
}

int solve_column(const Rebus* r, int col, int carry) {
    if (!is_feasible(r)) return 0;
    if (col == r->num_cols) return carry == 0;

    int list[MAX_LETTERS];
    int n = 0;
    for (int k = 0; k < r->col_num_addends[col]; k++) {
        int L = r->col_addends[col][k];
        if (digits[L] < 0) {
            int dup = 0;
            for (int j = 0; j < n; j++) if (list[j] == L) { dup = 1; break; }
            if (!dup) list[n++] = L;
        }
    }

    for (int i = 0; i < n - 1; i++) {
        for (int j = i + 1; j < n; j++) {
            if (llabs_ll(r->coeff[list[i]]) < llabs_ll(r->coeff[list[j]])) {
                int t = list[i];
                list[i] = list[j];
                list[j] = t;
            }
        }
    }

    return try_assign_column(r, col, carry, list, n, 0);
}

int solve(const Rebus* r) {
    start_timer_once();

    for (int i = 0; i < MAX_LETTERS; i++) digits[i] = -1;
    memset(used, 0, sizeof(used));
    return solve_column(r, 0, 0);
}

long long word_value(const char* word, const Rebus* r) {
    long long v = 0;
    for (const char* c = word; *c; c++)
        v = v * 10 + digits[r->letter_idx[(unsigned char)*c]];
    return v;
}

void print_solution(const Rebus* r) {
    for (int i = 0; i < r->num_addends; i++) {
        if (i > 0) printf(" + ");
        printf("%lld", word_value(r->addends[i], r));
    }
    printf(" = %lld\n", word_value(r->result, r));

    printf("Mapping: ");
    for (int i = 0; i < r->num_letters; i++) {
        if (i > 0) printf(", ");
        printf("%c=%d", r->letters[i], digits[i]);
    }
    printf("\n");
}

void process_line(const char* line) {
    Rebus rebus;
    if (!parse_rebus(line, &rebus)) {
        fprintf(stderr, "Parse error: %s", line);
        return;
    }

    clock_t start = clock();
    int ok = solve(&rebus);
    clock_t end = clock();

    double elapsed = (double)(end - start) / CLOCKS_PER_SEC;

    if (ok)
        print_solution(&rebus);
    else
        printf("No solution: %s", line);

    printf("Time: %.6f s\n", elapsed);
}

void run_keyboard_mode(void) {
    printf("Enter rebuses (empty string - exit):\n");

    char line[MAX_LINE];
    while (fgets(line, sizeof(line), stdin)) {
        int empty = 1;
        for (char* c = line; *c; c++)
            if (!is_space_char(*c)) { empty = 0; break; }
        if (empty) break;

        process_line(line);
        printf("\n");
    }
}

void run_file_mode(const char* path) {
    FILE* fp = fopen(path, "r");
    if (!fp) { perror(path); return; }

    char line[MAX_LINE];
    while (fgets(line, sizeof(line), fp))
        process_line(line);

    fclose(fp);
}

void print_total_time(void) {
    if (!timer_started) return;
    clock_t end = clock();
    printf("\n=== Total program time: %.6f s ===\n",
        (double)(end - program_start) / CLOCKS_PER_SEC);
}

int main(int argc, char* argv[]) {
    atexit(print_total_time);

    init_pow10();

    if (argc > 1) {
        run_file_mode(argv[1]);
        return 0;
    }

    printf("Choose:\n");
    printf("1 - Enter rebus with keyboard\n");
    printf("2 - Read from file\n");
    printf("0 - Exit\n\n");
    fflush(stdout);

    int mode = 0;
    if (scanf("%d", &mode) != 1) {
        fprintf(stderr, "Incorrect choice\n");
        return 1;
    }
    int ch;
    while ((ch = getchar()) != '\n' && ch != EOF) {}

    if (mode == 0) return 0;

    if (mode == 1) {
        run_keyboard_mode();
    }
    else if (mode == 2) {
        char path[MAX_LINE];
        printf("File path: ");
        fflush(stdout);
        if (!fgets(path, sizeof(path), stdin)) return 1;

        size_t n = strlen(path);
        while (n > 0 && (path[n - 1] == '\n' || path[n - 1] == '\r'))
            path[--n] = '\0';

        run_file_mode(path);
    }
    else {
        fprintf(stderr, "Unknown mode: %d\n", mode);
        return 1;
    }

    return 0;
}
