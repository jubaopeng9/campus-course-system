/*
 * 校园选课记录检索与大数据分析系统
 * 编译: gcc -o campus_course_system.exe campus_course_all.c
 * 或在Dev-C++中直接打开编译运行
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <time.h>

#ifdef _WIN32
#include <windows.h>
#endif

#define MAX_SID_LEN 13
#define MAX_NAME_LEN 32
#define MAX_COL_LEN 64
#define MAX_CID_LEN 9
#define MAX_CNAME_LEN 64
#define MAX_TERM_LEN 8
#define MAX_DATE_LEN 11
#define EXPIRE_DATE "2023-09-01"
#define DEFAULT_FILE "data/records.csv"
#define HASH_BUCKETS 10007
#define SORT_BUF 1000

typedef struct {
    char sid[MAX_SID_LEN];
    char name[MAX_NAME_LEN];
    char col[MAX_COL_LEN];
    char cid[MAX_CID_LEN];
    char cname[MAX_CNAME_LEN];
    double cred;
    char term[MAX_TERM_LEN];
    char date[MAX_DATE_LEN];
    int score;
} Rec;

typedef struct {
    char sid[MAX_SID_LEN];
    char cid[MAX_CID_LEN];
} Key;

typedef struct Node {
    Rec d;
    struct Node *p, *n;
} Node;

typedef struct {
    Node *h, *t;
    int sz;
} List;

typedef struct HNode {
    Key k;
    Rec d;
    struct HNode *n;
} HNode;

typedef struct {
    HNode **b;
    int bc, sz;
} Hash;

static void stress_test(void);
static void ext_sort(void);

/* 工具函数 */
static void trim(char *s) {
    size_t l;
    if (!s) return;
    l = strlen(s);
    while (l > 0 && (s[l-1] == '\n' || s[l-1] == '\r'))
        s[--l] = '\0';
}

static double ms(void) {
#ifdef _WIN32
    LARGE_INTEGER f, c;
    QueryPerformanceFrequency(&f);
    QueryPerformanceCounter(&c);
    return (double)c.QuadPart * 1000.0 / (double)f.QuadPart;
#else
    struct timeval t;
    gettimeofday(&t, NULL);
    return t.tv_sec * 1000.0 + t.tv_usec / 1000.0;
#endif
}

static void clr(void) {
    int c;
    while ((c = getchar()) != '\n' && c != EOF);
}

static int before(const char *a, const char *b) {
    return strcmp(a, b) < 0;
}

/* 记录操作 */
static int isdig(const char *s, int n) {
    int i;
    if ((int)strlen(s) != n) return 0;
    for (i = 0; i < n; i++)
        if (!isdigit((unsigned char)s[i])) return 0;
    return 1;
}

static int valid_date(const char *d) {
    int y, m, dd;
    if (strlen(d) != 10 || d[4] != '-' || d[7] != '-') return 0;
    if (sscanf(d, "%d-%d-%d", &y, &m, &dd) != 3) return 0;
    return y >= 2020 && y <= 2030 && m >= 1 && m <= 12 && dd >= 1 && dd <= 31;
}

static int validate(const Rec *r, char *e, int esz) {
    if (!r) { snprintf(e, esz, "null"); return 0; }
    if (!isdig(r->sid, 12)) { snprintf(e, esz, "bad sid"); return 0; }
    if (r->name[0] == '\0') { snprintf(e, esz, "empty name"); return 0; }
    if (r->col[0] == '\0') { snprintf(e, esz, "empty col"); return 0; }
    if ((int)strlen(r->cid) != 8) { snprintf(e, esz, "bad cid"); return 0; }
    if (r->cname[0] == '\0') { snprintf(e, esz, "empty cname"); return 0; }
    if (r->cred < 1.0 || r->cred > 4.0) { snprintf(e, esz, "bad cred"); return 0; }
    if (strlen(r->term) != 7 || r->term[4] != '-' ||
        (strcmp(r->term + 5, "01") != 0 && strcmp(r->term + 5, "02") != 0)) {
        snprintf(e, esz, "bad term"); return 0;
    }
    if (!valid_date(r->date)) { snprintf(e, esz, "bad date"); return 0; }
    if (r->score < 0 || r->score > 100) { snprintf(e, esz, "bad score"); return 0; }
    return 1;
}

static void mkkey(const Rec *r, Key *k) {
    strncpy(k->sid, r->sid, MAX_SID_LEN - 1);
    k->sid[MAX_SID_LEN - 1] = '\0';
    strncpy(k->cid, r->cid, MAX_CID_LEN - 1);
    k->cid[MAX_CID_LEN - 1] = '\0';
}

static int keyeq(const Key *a, const Key *b) {
    return strcmp(a->sid, b->sid) == 0 && strcmp(a->cid, b->cid) == 0;
}

static void printrec(const Rec *r) {
    printf("%-12s %-8s %-16s %-8s %-20s %4.1f %6s %10s %3d\n",
           r->sid, r->name, r->col, r->cid, r->cname,
           r->cred, r->term, r->date, r->score);
}

static int readrec(Rec *r) {
    char b[64];
    memset(r, 0, sizeof(*r));
    printf("学号: ");
    if (scanf("%12s", r->sid) != 1) return 0;
    printf("姓名: ");
    if (scanf("%31s", r->name) != 1) return 0;
    printf("学院: ");
    if (scanf("%63s", r->col) != 1) return 0;
    printf("课号: ");
    if (scanf("%8s", r->cid) != 1) return 0;
    printf("课名: ");
    if (scanf("%63s", r->cname) != 1) return 0;
    printf("学分: ");
    if (scanf("%63s", b) != 1) return 0;
    r->cred = atof(b);
    printf("学期: ");
    if (scanf("%7s", r->term) != 1) return 0;
    printf("日期: ");
    if (scanf("%10s", r->date) != 1) return 0;
    printf("成绩: ");
    if (scanf("%63s", b) != 1) return 0;
    r->score = atoi(b);
    return 1;
}

/* 双向链表 */
static List *mklist(void) {
    return (List *)calloc(1, sizeof(List));
}

static void freelist(List *l) {
    Node *n, *nx;
    if (!l) return;
    n = l->h;
    while (n) { nx = n->n; free(n); n = nx; }
    free(l);
}

static Node *findnode(List *l, const Key *k) {
    Node *n = l->h;
    Key nk;
    while (n) {
        mkkey(&n->d, &nk);
        if (keyeq(&nk, k)) return n;
        n = n->n;
    }
    return NULL;
}

static int ins(List *l, const Rec *r) {
    Node *n;
    Key k;
    if (!l || !r) return -1;
    mkkey(r, &k);
    if (findnode(l, &k)) return -2;
    n = (Node *)malloc(sizeof(Node));
    if (!n) return -3;
    n->d = *r;
    n->n = NULL;
    n->p = l->t;
    if (l->t) l->t->n = n;
    else l->h = n;
    l->t = n;
    l->sz++;
    return 0;
}

static int del(List *l, const Key *k) {
    Node *n;
    if (!l || !k) return -1;
    n = findnode(l, k);
    if (!n) return -2;
    if (n->p) n->p->n = n->n;
    else l->h = n->n;
    if (n->n) n->n->p = n->p;
    else l->t = n->p;
    free(n);
    l->sz--;
    return 0;
}

static int upd(List *l, const Key *k, int s) {
    Node *n;
    if (!l || !k) return -1;
    n = findnode(l, k);
    if (!n) return -2;
    n->d.score = s;
    return 0;
}

static Rec *findex(List *l, const char *f, const char *v) {
    Node *n;
    if (!l || !f || !v) return NULL;
    for (n = l->h; n; n = n->n) {
        if (strcmp(f, "sid") == 0 && strcmp(n->d.sid, v) == 0) return &n->d;
        if (strcmp(f, "name") == 0 && strcmp(n->d.name, v) == 0) return &n->d;
        if (strcmp(f, "cname") == 0 && strcmp(n->d.cname, v) == 0) return &n->d;
        if (strcmp(f, "col") == 0 && strcmp(n->d.col, v) == 0) return &n->d;
    }
    return NULL;
}

static int fuzz(List *l, const char *f, const char *p, Rec **o, int *c) {
    Node *n;
    Rec *tmp;
    int cap = 16, cnt = 0;
    if (!l || !f || !p || !o || !c) return -1;
    *o = (Rec *)malloc(cap * sizeof(Rec));
    if (!*o) return -2;
    for (n = l->h; n; n = n->n) {
        int m = 0;
        if (strcmp(f, "cname") == 0 && strstr(n->d.cname, p)) m = 1;
        else if (strcmp(f, "name") == 0 && strstr(n->d.name, p)) m = 1;
        if (m) {
            if (cnt >= cap) {
                cap *= 2;
                tmp = (Rec *)realloc(*o, cap * sizeof(Rec));
                if (!tmp) { free(*o); *o = NULL; return -3; }
                *o = tmp;
            }
            (*o)[cnt++] = n->d;
        }
    }
    *c = cnt;
    return 0;
}

static int toarr(List *l, Rec **a, int *c) {
    Node *n;
    Rec *buf;
    int i = 0;
    if (!l || !a || !c) return -1;
    buf = (Rec *)malloc(l->sz * sizeof(Rec));
    if (!buf && l->sz > 0) return -2;
    for (n = l->h; n; n = n->n)
        buf[i++] = n->d;
    *a = buf;
    *c = l->sz;
    return 0;
}

static int lsz(const List *l) {
    return l ? l->sz : 0;
}

/* 哈希表 */
static unsigned long hf(const char *s) {
    unsigned long h = 5381;
    int c;
    while ((c = *s++))
        h = ((h << 5) + h) + (unsigned long)c;
    return h;
}

static Hash *mkhash(int n) {
    Hash *t = (Hash *)calloc(1, sizeof(Hash));
    if (!t) return NULL;
    t->bc = n > 0 ? n : HASH_BUCKETS;
    t->b = (HNode **)calloc(t->bc, sizeof(HNode *));
    if (!t->b) { free(t); return NULL; }
    return t;
}

static void freehash(Hash *t) {
    int i;
    if (!t) return;
    for (i = 0; i < t->bc; i++) {
        HNode *n = t->b[i];
        while (n) { HNode *nx = n->n; free(n); n = nx; }
    }
    free(t->b);
    free(t);
}

static int hins(Hash *t, const Rec *r) {
    char ks[64];
    Key k;
    int idx;
    HNode *n;
    if (!t || !r) return -1;
    mkkey(r, &k);
    snprintf(ks, sizeof(ks), "%s#%s", k.sid, k.cid);
    idx = (int)(hf(ks) % (unsigned long)t->bc);
    for (n = t->b[idx]; n; n = n->n)
        if (keyeq(&n->k, &k)) return -2;
    n = (HNode *)malloc(sizeof(HNode));
    if (!n) return -3;
    n->k = k;
    n->d = *r;
    n->n = t->b[idx];
    t->b[idx] = n;
    t->sz++;
    return 0;
}

static int hdel(Hash *t, const Key *k) {
    char ks[64];
    int idx;
    HNode *n, *prev = NULL;
    if (!t || !k) return -1;
    snprintf(ks, sizeof(ks), "%s#%s", k->sid, k->cid);
    idx = (int)(hf(ks) % (unsigned long)t->bc);
    for (n = t->b[idx]; n; n = n->n) {
        if (keyeq(&n->k, k)) {
            if (prev) prev->n = n->n;
            else t->b[idx] = n->n;
            free(n);
            t->sz--;
            return 0;
        }
        prev = n;
    }
    return -2;
}

static int hupd(Hash *t, const Key *k, int s) {
    char ks[64];
    int idx;
    HNode *n;
    snprintf(ks, sizeof(ks), "%s#%s", k->sid, k->cid);
    idx = (int)(hf(ks) % (unsigned long)t->bc);
    for (n = t->b[idx]; n; n = n->n)
        if (keyeq(&n->k, k)) { n->d.score = s; return 0; }
    return -2;
}

static Rec *hfind(Hash *t, const char *f, const char *v) {
    int i;
    HNode *n;
    if (!t || !f || !v) return NULL;
    if (strcmp(f, "sid") == 0) {
        char ks[64];
        int idx;
        snprintf(ks, sizeof(ks), "%s#", v);
        idx = (int)(hf(ks) % (unsigned long)t->bc);
        for (n = t->b[idx]; n; n = n->n)
            if (strcmp(n->d.sid, v) == 0) return &n->d;
        return NULL;
    }
    for (i = 0; i < t->bc; i++)
        for (n = t->b[i]; n; n = n->n) {
            if (strcmp(f, "name") == 0 && strcmp(n->d.name, v) == 0) return &n->d;
            if (strcmp(f, "cname") == 0 && strcmp(n->d.cname, v) == 0) return &n->d;
            if (strcmp(f, "col") == 0 && strcmp(n->d.col, v) == 0) return &n->d;
        }
    return NULL;
}

/* CSV读写 */
static int csvload(const char *p, List *l, Hash *h, int *ld) {
    FILE *f;
    char ln[1024];
    int c = 0;
    char e[128];
    f = fopen(p, "r");
    if (!f) return -1;
    if (!fgets(ln, sizeof(ln), f)) { fclose(f); return -2; }
    while (fgets(ln, sizeof(ln), f)) {
        Rec r;
        char *tk;
        int fi = 0;
        memset(&r, 0, sizeof(r));
        tk = strtok(ln, ",");
        while (tk && fi < 9) {
            trim(tk);
            switch (fi) {
                case 0: strncpy(r.sid, tk, MAX_SID_LEN - 1); break;
                case 1: strncpy(r.name, tk, MAX_NAME_LEN - 1); break;
                case 2: strncpy(r.col, tk, MAX_COL_LEN - 1); break;
                case 3: strncpy(r.cid, tk, MAX_CID_LEN - 1); break;
                case 4: strncpy(r.cname, tk, MAX_CNAME_LEN - 1); break;
                case 5: r.cred = atof(tk); break;
                case 6: strncpy(r.term, tk, MAX_TERM_LEN - 1); break;
                case 7: strncpy(r.date, tk, MAX_DATE_LEN - 1); break;
                case 8: r.score = atoi(tk); break;
            }
            fi++;
            tk = strtok(NULL, ",");
        }
        if (fi < 9) continue;
        if (!validate(&r, e, sizeof(e))) continue;
        if (ins(l, &r) != 0) continue;
        if (hins(h, &r) != 0) {
            Key k;
            mkkey(&r, &k);
            del(l, &k);
            continue;
        }
        c++;
    }
    fclose(f);
    if (ld) *ld = c;
    return 0;
}

static int csvsave(const char *p, const List *l) {
    FILE *f;
    Node *n;
    if (!l) return -1;
    f = fopen(p, "w");
    if (!f) return -2;
    fprintf(f, "sid,name,col,cid,cname,cred,term,date,score\n");
    for (n = l->h; n; n = n->n) {
        Rec *r = &n->d;
        fprintf(f, "%s,%s,%s,%s,%s,%.1f,%s,%s,%d\n",
                r->sid, r->name, r->col, r->cid, r->cname,
                r->cred, r->term, r->date, r->score);
    }
    fclose(f);
    return 0;
}

static int csvexp(const char *p, const Rec *a, int c) {
    FILE *f;
    int i;
    f = fopen(p, "w");
    if (!f) return -1;
    fprintf(f, "sid,name,col,cid,cname,cred,term,date,score\n");
    for (i = 0; i < c; i++) {
        Rec *r = &a[i];
        fprintf(f, "%s,%s,%s,%s,%s,%.1f,%s,%s,%d\n",
                r->sid, r->name, r->col, r->cid, r->cname,
                r->cred, r->term, r->date, r->score);
    }
    fclose(f);
    return 0;
}

/* 排序比较函数 */
static int cmpf(const void *a, const void *b) {
    return ((const Rec *)a)->score - ((const Rec *)b)->score;
}

static int cmpsid(const void *a, const void *b) {
    return strcmp(((const Rec *)a)->sid, ((const Rec *)b)->sid);
}

/* 统计分析 */
static void do_stats(Rec *a, int n) {
    int i, j;

    printf("\n--- 课程选课人数 ---\n");
    printf("%-10s %-20s %6s\n", "cid", "cname", "cnt");
    for (i = 0; i < n; i++) {
        int seen = 0, c = 0, k;
        for (j = 0; j < i; j++)
            if (strcmp(a[j].cid, a[i].cid) == 0) { seen = 1; break; }
        if (seen) continue;
        for (k = 0; k < n; k++)
            if (strcmp(a[k].cid, a[i].cid) == 0) c++;
        printf("%-10s %-20s %6d\n", a[i].cid, a[i].cname, c);
    }

    printf("\n--- 学生选课与学分 ---\n");
    printf("%-12s %-8s %6s %8s\n", "sid", "name", "courses", "credits");
    for (i = 0; i < n; i++) {
        int seen = 0, co = 0, k;
        double cr = 0;
        for (j = 0; j < i; j++)
            if (strcmp(a[j].sid, a[i].sid) == 0) { seen = 1; break; }
        if (seen) continue;
        for (k = 0; k < n; k++)
            if (strcmp(a[k].sid, a[i].sid) == 0) { co++; cr += a[k].cred; }
        printf("%-12s %-8s %6d %8.1f\n", a[i].sid, a[i].name, co, cr);
    }

    printf("\n--- 学院分布 ---\n");
    printf("%-24s %6s\n", "col", "cnt");
    for (i = 0; i < n; i++) {
        int seen = 0, c = 0, k;
        for (j = 0; j < i; j++)
            if (strcmp(a[j].col, a[i].col) == 0) { seen = 1; break; }
        if (seen) continue;
        for (k = 0; k < n; k++)
            if (strcmp(a[k].col, a[i].col) == 0) c++;
        printf("%-24s %6d\n", a[i].col, c);
    }

    printf("\n--- 学期分布 ---\n");
    printf("%-8s %8s %8s\n", "term", "stu", "courses");
    for (i = 0; i < n; i++) {
        int seen = 0, st = 0, co = 0, k, m;
        for (j = 0; j < i; j++)
            if (strcmp(a[j].term, a[i].term) == 0) { seen = 1; break; }
        if (seen) continue;
        for (k = 0; k < n; k++)
            if (strcmp(a[k].term, a[i].term) == 0) st++;
        for (k = 0; k < n; k++) {
            int dup = 0;
            if (strcmp(a[k].term, a[i].term) != 0) continue;
            for (m = 0; m < k; m++)
                if (strcmp(a[m].term, a[i].term) == 0 && strcmp(a[m].cid, a[k].cid) == 0) { dup = 1; break; }
            if (!dup) co++;
        }
        printf("%-8s %8d %8d\n", a[i].term, st, co);
    }

    printf("\n--- 成绩分布 ---\n");
    {
        int ex = 0, go = 0, me = 0, pa = 0, fa = 0;
        for (i = 0; i < n; i++) {
            int s = a[i].score;
            if (s >= 90) ex++;
            else if (s >= 80) go++;
            else if (s >= 70) me++;
            else if (s >= 60) pa++;
            else fa++;
        }
        printf("优秀(90-100): %d\n", ex);
        printf("良好(80-89):  %d\n", go);
        printf("中等(70-79):  %d\n", me);
        printf("及格(60-69):  %d\n", pa);
        printf("不及格(<60):  %d\n", fa);
    }
}

/* 压力测试 */
static void stress_test(void) {
    char path[256];
    List *l;
    Hash *h;
    Rec *all = NULL;
    int total = 0, ld = 0, i;
    int sz[] = {1000, 10000, 50000, 100000};
    int si;

    printf("数据文件路径 [data/records_10k.csv]: ");
    clr();
    if (!fgets(path, sizeof(path), stdin) || path[0] == '\0')
        strncpy(path, "data/records_10k.csv", sizeof(path) - 1);
    trim(path);

    l = mklist();
    h = mkhash(HASH_BUCKETS);
    if (csvload(path, l, h, &ld) != 0 || ld == 0) {
        printf("无法加载: %s\n请先生成10万条数据\n", path);
        freelist(l);
        freehash(h);
        return;
    }
    toarr(l, &all, &total);
    freelist(l);
    freehash(h);

    printf("\n========== 压力测试 ==========\n");
    printf("数据: %s, %d条\n", path, total);
    printf("%-12s %8s %12s %12s\n", "op", "size", "list_ms", "hash_ms");
    printf("------------ -------- ------------ ------------\n");

    for (si = 0; si < 4; si++) {
        int szv = sz[si];
        Key *keys;
        double t1, t2;
        if (szv > total) { printf("(数据不足%d)\n", szv); continue; }
        keys = (Key *)malloc(szv * sizeof(Key));
        for (i = 0; i < szv; i++) mkkey(&all[i], &keys[i]);

        { List *ll = mklist(); t1 = ms(); for (i = 0; i < szv; i++) ins(ll, &all[i]); t1 = ms() - t1; freelist(ll); }
        { Hash *hh = mkhash(HASH_BUCKETS); t2 = ms(); for (i = 0; i < szv; i++) hins(hh, &all[i]); t2 = ms() - t2; freehash(hh); }
        printf("insert      %8d %10.3f ms %10.3f ms\n", szv, t1, t2);

        { List *ll = mklist(); for (i = 0; i < szv; i++) ins(ll, &all[i]); t1 = ms(); for (i = 0; i < szv; i++) findex(ll, "sid", keys[i].sid); t1 = ms() - t1; freelist(ll); }
        { Hash *hh = mkhash(HASH_BUCKETS); for (i = 0; i < szv; i++) hins(hh, &all[i]); t2 = ms(); for (i = 0; i < szv; i++) hfind(hh, "sid", keys[i].sid); t2 = ms() - t2; freehash(hh); }
        printf("find        %8d %10.3f ms %10.3f ms\n", szv, t1, t2);

        { int half = szv / 2 > 0 ? szv / 2 : 1;
          List *ll = mklist(); for (i = 0; i < szv; i++) ins(ll, &all[i]); t1 = ms(); for (i = 0; i < half; i++) del(ll, &keys[i]); t1 = ms() - t1; freelist(ll); }
        { int half = szv / 2 > 0 ? szv / 2 : 1;
          Hash *hh = mkhash(HASH_BUCKETS); for (i = 0; i < szv; i++) hins(hh, &all[i]); t2 = ms(); for (i = 0; i < half; i++) hdel(hh, &keys[i]); t2 = ms() - t2; freehash(hh); }
        printf("delete      %8d %10.3f ms %10.3f ms\n", szv, t1, t2);

        free(keys);
    }
    free(all);
    printf("\n结论: 链表O(n)线性增长, 哈希O(1)基本恒定\n");
}

/* 外部排序 */
static void ext_sort(void) {
    char ip[256], op[256], tp[256], ln[1024], hd[256];
    FILE *fin;
    int bs = SORT_BUF;
    int tr = 0, reads = 0, writes = 0, cc = 0, rn = 0;
    double st;
    int i;

    printf("输入文件 [data/records_10k.csv]: ");
    clr();
    if (!fgets(ip, sizeof(ip), stdin) || ip[0] == '\0')
        strncpy(ip, "data/records_10k.csv", sizeof(ip) - 1);
    trim(ip);
    printf("输出文件 [data/sorted_output.csv]: ");
    if (!fgets(op, sizeof(op), stdin) || op[0] == '\0')
        strncpy(op, "data/sorted_output.csv", sizeof(op) - 1);
    trim(op);

    fin = fopen(ip, "r");
    if (!fin) { printf("无法打开: %s\n", ip); return; }
    st = ms();

    printf("\n========== 外部排序 ==========\n");
    printf("缓冲区: %d条\n\n", bs);
    printf("[Phase 1] 分块排序...\n");

    {
        Rec *buf = (Rec *)malloc(bs * sizeof(Rec));
        int bc = 0;
        fgets(ln, sizeof(ln), fin);
        while (fgets(ln, sizeof(ln), fin)) {
            char *tk;
            Rec r;
            char *sv = ln;
            int fi = 0;
            memset(&r, 0, sizeof(r));
            tk = strtok(sv, ",");
            while (tk && fi < 9) {
                trim(tk);
                switch (fi) {
                    case 0: strncpy(r.sid, tk, MAX_SID_LEN - 1); break;
                    case 1: strncpy(r.name, tk, MAX_NAME_LEN - 1); break;
                    case 2: strncpy(r.col, tk, MAX_COL_LEN - 1); break;
                    case 3: strncpy(r.cid, tk, MAX_CID_LEN - 1); break;
                    case 4: strncpy(r.cname, tk, MAX_CNAME_LEN - 1); break;
                    case 5: r.cred = atof(tk); break;
                    case 6: strncpy(r.term, tk, MAX_TERM_LEN - 1); break;
                    case 7: strncpy(r.date, tk, MAX_DATE_LEN - 1); break;
                    case 8: r.score = atoi(tk); break;
                }
                fi++;
                tk = strtok(NULL, ",");
            }
            if (fi >= 9) buf[bc++] = r;
            tr++;
            if (bc >= bs) {
                FILE *ft;
                int k;
                qsort(buf, bc, sizeof(Rec), cmpsid);
                sprintf(tp, "data/tmp_%d.csv", cc);
                ft = fopen(tp, "w");
                fprintf(ft, "sid,name,col,cid,cname,cred,term,date,score\n");
                for (k = 0; k < bc; k++) {
                    Rec *r = &buf[k];
                    fprintf(ft, "%s,%s,%s,%s,%s,%.1f,%s,%s,%d\n",
                            r->sid, r->name, r->col, r->cid, r->cname,
                            r->cred, r->term, r->date, r->score);
                }
                fclose(ft);
                writes += bc;
                printf("  tmp_%d.csv: %d条\n", cc, bc);
                cc++;
                bc = 0;
            }
        }
        if (bc > 0) {
            FILE *ft;
            int k;
            qsort(buf, bc, sizeof(Rec), cmpsid);
            sprintf(tp, "data/tmp_%d.csv", cc);
            ft = fopen(tp, "w");
            fprintf(ft, "sid,name,col,cid,cname,cred,term,date,score\n");
            for (k = 0; k < bc; k++) {
                Rec *r = &buf[k];
                fprintf(ft, "%s,%s,%s,%s,%s,%.1f,%s,%s,%d\n",
                        r->sid, r->name, r->col, r->cid, r->cname,
                        r->cred, r->term, r->date, r->score);
            }
            fclose(ft);
            writes += bc;
            printf("  tmp_%d.csv: %d条\n", cc, bc);
            cc++;
        }
        free(buf);
    }
    fclose(fin);
    reads = tr;
    printf("  完成: %d条分成%d块\n\n", tr, cc);

    printf("[Phase 2] 多路归并...\n");
    {
        FILE **fp, *fo;
        Rec *hp;
        int *cr;
        int ac = 0;
        fp = (FILE **)malloc(cc * sizeof(FILE *));
        hp = (Rec *)malloc(cc * sizeof(Rec));
        cr = (int *)malloc(cc * sizeof(int));
        for (i = 0; i < cc; i++) {
            sprintf(tp, "data/tmp_%d.csv", i);
            fp[i] = fopen(tp, "r");
            if (fp[i]) {
                fgets(hd, sizeof(hd), fp[i]);
                if (fgets(ln, sizeof(ln), fp[i])) {
                    char *sv = ln;
                    Rec r;
                    char *tk;
                    int fi = 0;
                    memset(&r, 0, sizeof(r));
                    tk = strtok(sv, ",");
                    while (tk && fi < 9) {
                        trim(tk);
                        switch (fi) {
                            case 0: strncpy(r.sid, tk, MAX_SID_LEN - 1); break;
                            case 1: strncpy(r.name, tk, MAX_NAME_LEN - 1); break;
                            case 2: strncpy(r.col, tk, MAX_COL_LEN - 1); break;
                            case 3: strncpy(r.cid, tk, MAX_CID_LEN - 1); break;
                            case 4: strncpy(r.cname, tk, MAX_CNAME_LEN - 1); break;
                            case 5: r.cred = atof(tk); break;
                            case 6: strncpy(r.term, tk, MAX_TERM_LEN - 1); break;
                            case 7: strncpy(r.date, tk, MAX_DATE_LEN - 1); break;
                            case 8: r.score = atoi(tk); break;
                        }
                        fi++;
                        tk = strtok(NULL, ",");
                    }
                    if (fi >= 9) { hp[i] = r; cr[i] = 1; ac++; }
                    else cr[i] = 0;
                } else cr[i] = 0;
            } else cr[i] = 0;
        }
        reads += ac;
        fo = fopen(op, "w");
        fprintf(fo, "sid,name,col,cid,cname,cred,term,date,score\n");
        while (ac > 0) {
            int mn = -1;
            for (i = 0; i < cc; i++)
                if (cr[i] && (mn == -1 || cmpsid(&hp[i], &hp[mn]) < 0))
                    mn = i;
            if (mn == -1) break;
            {
                Rec *r = &hp[mn];
                fprintf(fo, "%s,%s,%s,%s,%s,%.1f,%s,%s,%d\n",
                        r->sid, r->name, r->col, r->cid, r->cname,
                        r->cred, r->term, r->date, r->score);
            }
            writes++;
            rn++;
            if (fgets(ln, sizeof(ln), fp[mn])) {
                char *sv = ln;
                Rec r;
                char *tk;
                int fi = 0;
                memset(&r, 0, sizeof(r));
                tk = strtok(sv, ",");
                while (tk && fi < 9) {
                    trim(tk);
                    switch (fi) {
                        case 0: strncpy(r.sid, tk, MAX_SID_LEN - 1); break;
                        case 1: strncpy(r.name, tk, MAX_NAME_LEN - 1); break;
                        case 2: strncpy(r.col, tk, MAX_COL_LEN - 1); break;
                        case 3: strncpy(r.cid, tk, MAX_CID_LEN - 1); break;
                        case 4: strncpy(r.cname, tk, MAX_CNAME_LEN - 1); break;
                        case 5: r.cred = atof(tk); break;
                        case 6: strncpy(r.term, tk, MAX_TERM_LEN - 1); break;
                        case 7: strncpy(r.date, tk, MAX_DATE_LEN - 1); break;
                        case 8: r.score = atoi(tk); break;
                    }
                    fi++;
                    tk = strtok(NULL, ",");
                }
                if (fi >= 9) { hp[mn] = r; reads++; }
                else { cr[mn] = 0; ac--; }
            } else { cr[mn] = 0; ac--; }
        }
        fclose(fo);
        for (i = 0; i < cc; i++)
            if (fp[i]) fclose(fp[i]);
        free(fp);
        free(hp);
        free(cr);
    }
    for (i = 0; i < cc; i++) {
        sprintf(tp, "data/tmp_%d.csv", i);
        remove(tp);
    }
    {
        double el = ms() - st;
        printf("  完成: 输出%d条\n\n", rn);
        printf("========== 统计 ==========\n");
        printf("  总记录: %d\n", tr);
        printf("  块数: %d\n", cc);
        printf("  缓冲区: %d\n", bs);
        printf("  读: %d次 写: %d次 共%d次\n", reads, writes, reads + writes);
        printf("  耗时: %.1f ms\n", el);
        printf("  输出: %s\n", op);
        printf("  复杂度: O(n*log(k)*buf)\n");
        printf("==================================\n");
    }
}

/* 主程序 */
typedef struct {
    List *l;
    Hash *h;
    int dirty;
} Ctx;

static void show_menu(void) {
    printf("\n===== 校园选课系统 =====\n");
    printf(" 1. 插入\n 2. 删除\n 3. 修改成绩\n 4. 精确查找\n 5. 模糊查找\n");
    printf(" 6. 筛选导出\n 7. 排序\n 8. 统计\n 9. 清理过期\n");
    printf("10. 性能对比\n11. 压力测试(10万)\n12. 外部排序\n 0. 退出\n");
    printf("选择: ");
}

int main(void) {
#ifdef _WIN32
    SetConsoleOutputCP(936);
#endif
    Ctx c;
    int ld = 0, ch, run = 1;
    c.l = mklist();
    c.h = mkhash(HASH_BUCKETS);
    c.dirty = 0;

    if (csvload(DEFAULT_FILE, c.l, c.h, &ld) == 0)
        printf("已加载%d条\n", ld);
    else
        printf("未找到数据文件\n");

    while (run) {
        printf("\n当前: %d条\n", lsz(c.l));
        show_menu();
        if (scanf("%d", &ch) != 1) { clr(); continue; }

        switch (ch) {
        case 1: {
            Rec r;
            char e[128];
            if (!readrec(&r)) { printf("失败\n"); break; }
            if (!validate(&r, e, sizeof(e))) { printf("无效: %s\n", e); break; }
            if (ins(c.l, &r) == 0) printf("OK\n");
            else printf("重复\n");
            break;
        }
        case 2: {
            Key k;
            printf("学号: ");
            scanf("%12s", k.sid);
            printf("课号: ");
            scanf("%8s", k.cid);
            if (del(c.l, &k) == 0 && hdel(c.h, &k) == 0) printf("OK\n");
            else printf("未找到\n");
            break;
        }
        case 3: {
            Key k;
            int s;
            printf("学号: ");
            scanf("%12s", k.sid);
            printf("课号: ");
            scanf("%8s", k.cid);
            printf("新成绩: ");
            scanf("%d", &s);
            if (upd(c.l, &k, s) == 0 && hupd(c.h, &k, s) == 0) printf("OK\n");
            else printf("失败\n");
            break;
        }
        case 4: {
            char f[32], v[64];
            Rec *r;
            printf("字段(sid/name/cname/col): ");
            scanf("%31s", f);
            printf("值: ");
            scanf("%63s", v);
            r = hfind(c.h, f, v);
            if (!r) r = findex(c.l, f, v);
            if (r) {
                printf("%-12s %-8s %-16s %-8s %-20s %4s %6s %10s %3s\n",
                       "sid", "name", "col", "cid", "cname", "cred", "term", "date", "score");
                printrec(r);
            } else printf("未找到\n");
            break;
        }
        case 5: {
            char f[32], p[64];
            Rec *o = NULL;
            int n = 0;
            printf("字段(cname/name): ");
            scanf("%31s", f);
            printf("关键词: ");
            scanf("%63s", p);
            if (fuzz(c.l, f, p, &o, &n) == 0) {
                int i;
                printf("%-12s %-8s %-16s %-8s %-20s %4s %6s %10s %3s\n",
                       "sid", "name", "col", "cid", "cname", "cred", "term", "date", "score");
                for (i = 0; i < n; i++) printrec(&o[i]);
                printf("共%d条\n", n);
                free(o);
            } else printf("失败\n");
            break;
        }
        case 6: {
            Rec *a = NULL, *o = NULL;
            int ac = 0, oc = 0, i;
            char ep[128];
            int uc = 0, ut = 0, us = 0, ue = 0;
            int sm = 0, st2 = 0;
            char cv[64], tv[8], col2[64];
            if (toarr(c.l, &a, &ac) != 0) { printf("无数据\n"); break; }
            printf("按课名?0/1: ");
            scanf("%d", &uc);
            if (uc) { printf("课名: "); scanf("%63s", cv); }
            printf("按学期?0/1: ");
            scanf("%d", &ut);
            if (ut) { printf("学期: "); scanf("%7s", tv); }
            printf("按成绩?0/1: ");
            scanf("%d", &us);
            if (us) { printf("最低: "); scanf("%d", &sm); printf("最高: "); scanf("%d", &st2); }
            printf("按学院?0/1: ");
            scanf("%d", &ue);
            if (ue) { printf("学院: "); scanf("%63s", col2); }
            o = (Rec *)malloc(ac * sizeof(Rec));
            for (i = 0; i < ac; i++) {
                int ok = 1;
                if (uc && !strstr(a[i].cname, cv)) ok = 0;
                if (ut && strcmp(a[i].term, tv) != 0) ok = 0;
                if (us && (a[i].score < sm || a[i].score > st2)) ok = 0;
                if (ue && strcmp(a[i].col, col2) != 0) ok = 0;
                if (ok) o[oc++] = a[i];
            }
            printf("%-12s %-8s %-16s %-8s %-20s %4s %6s %10s %3s\n",
                   "sid", "name", "col", "cid", "cname", "cred", "term", "date", "score");
            for (i = 0; i < oc; i++) printrec(&o[i]);
            printf("共%d条\n", oc);
            printf("导出路径(回车跳过): ");
            clr();
            if (fgets(ep, sizeof(ep), stdin)) {
                trim(ep);
                if (ep[0] != '\0' && csvexp(ep, o, oc) == 0) printf("已导出\n");
            }
            free(a);
            free(o);
            break;
        }
        case 7: {
            Rec *a = NULL;
            int n = 0, i;
            if (toarr(c.l, &a, &n) != 0 || n == 0) { printf("无数据\n"); free(a); break; }
            qsort(a, n, sizeof(Rec), cmpf);
            printf("%-12s %-8s %-16s %-8s %-20s %4s %6s %10s %3s\n",
                   "sid", "name", "col", "cid", "cname", "cred", "term", "date", "score");
            for (i = 0; i < n; i++) printrec(&a[i]);
            free(a);
            break;
        }
        case 8: {
            Rec *a = NULL;
            int n = 0;
            if (toarr(c.l, &a, &n) != 0 || n == 0) { printf("无数据\n"); break; }
            do_stats(a, n);
            free(a);
            break;
        }
        case 9: {
            Rec *a = NULL;
            int n = 0, i, ex = 0, kc = 0;
            Key *keys = NULL;
            char cf;
            if (toarr(c.l, &a, &n) != 0) break;
            for (i = 0; i < n; i++)
                if (before(a[i].date, EXPIRE_DATE)) ex++;
            printf("将删除%d条(早于%s)? y/n: ", ex, EXPIRE_DATE);
            scanf(" %c", &cf);
            if (cf != 'y' && cf != 'Y') { printf("取消\n"); free(a); break; }
            keys = (Key *)malloc(ex * sizeof(Key));
            for (i = 0; i < n; i++)
                if (before(a[i].date, EXPIRE_DATE))
                    mkkey(&a[i], &keys[kc++]);
            for (i = 0; i < kc; i++) {
                del(c.l, &keys[i]);
                hdel(c.h, &keys[i]);
            }
            printf("删除%d条\n", kc);
            free(keys);
            free(a);
            break;
        }
        case 10: {
            char pp[256];
            List *ll;
            Hash *hh;
            int ld2 = 0;
            printf("数据路径[%s]: ", DEFAULT_FILE);
            clr();
            if (!fgets(pp, sizeof(pp), stdin) || pp[0] == '\0')
                strncpy(pp, DEFAULT_FILE, sizeof(pp) - 1);
            trim(pp);
            ll = mklist();
            hh = mkhash(HASH_BUCKETS);
            if (csvload(pp, ll, hh, &ld2) == 0 && ld2 > 0) {
                Rec *a = NULL;
                int n = 0, si;
                int sz3[] = {100, 1000, 10000};
                toarr(ll, &a, &n);
                freelist(ll);
                freehash(hh);
                printf("\n=== 性能对比 ===\n");
                printf("%-8s %8s %10s %10s\n", "op", "size", "list", "hash");
                for (si = 0; si < 3; si++) {
                    int szv = sz3[si];
                    Key *keys;
                    int ii;
                    double t1, t2;
                    if (szv > n) continue;
                    keys = (Key *)malloc(szv * sizeof(Key));
                    for (ii = 0; ii < szv; ii++) mkkey(&a[ii], &keys[ii]);
                    { List *l2 = mklist(); t1 = ms(); for (ii = 0; ii < szv; ii++) ins(l2, &a[ii]); t1 = ms() - t1; freelist(l2); printf("insert    %8d %9.3f ", szv, t1); }
                    { Hash *h2 = mkhash(HASH_BUCKETS); t2 = ms(); for (ii = 0; ii < szv; ii++) hins(h2, &a[ii]); t2 = ms() - t2; freehash(h2); printf("%9.3f\n", t2); }
                    { List *l2 = mklist(); for (ii = 0; ii < szv; ii++) ins(l2, &a[ii]); t1 = ms(); for (ii = 0; ii < szv; ii++) findex(l2, "sid", keys[ii].sid); t1 = ms() - t1; freelist(l2); printf("find      %8d %9.3f ", szv, t1); }
                    { Hash *h2 = mkhash(HASH_BUCKETS); for (ii = 0; ii < szv; ii++) hins(h2, &a[ii]); t2 = ms(); for (ii = 0; ii < szv; ii++) hfind(h2, "sid", keys[ii].sid); t2 = ms() - t2; freehash(h2); printf("%9.3f\n", t2); }
                    free(keys);
                }
                free(a);
            } else {
                freelist(ll);
                freehash(hh);
                printf("加载失败\n");
            }
            break;
        }
        case 11:
            stress_test();
            break;
        case 12:
            ext_sort();
            break;
        case 0:
            csvsave(DEFAULT_FILE, c.l);
            printf("已保存\n");
            run = 0;
            break;
        default:
            printf("无效\n");
            break;
        }
    }
    freehash(c.h);
    freelist(c.l);
    return 0;
}
