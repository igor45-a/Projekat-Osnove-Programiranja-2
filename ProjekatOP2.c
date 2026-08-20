#include <stdio.h>
#include <stdlib.h>
#include <stdbool.h>
#include <limits.h>
#include <time.h>

#define INF INT_MAX

typedef struct CvorGraf {
    int cilj;
    int tezina;
    struct CvorGraf* sledeci;
} CvorGraf;

typedef struct {
    CvorGraf** glave;
    int brojCvorova;
    long long brojGrana;
} Graf;

typedef struct {
    int cvor;
    int udaljenost;
} MinApsCvor;

typedef struct {
    MinApsCvor* niz;
    int kapacitet;
    int velicina;
    int* pozicije;
} MinAps;

typedef struct {
    int u;
    int v;
} Par;


Graf* napraviGraf(int V) {
    Graf* g = (Graf*)malloc(sizeof(Graf));
    if (!g) return NULL;
    g->brojCvorova = V;
    g->brojGrana = 0;
    g->glave = (CvorGraf**)calloc(V, sizeof(CvorGraf*));
    if (!g->glave) {
        free(g);
        return NULL;
    }
    return g;
}

void dodajBrzuGranu(Graf* g, int u, int v, int w) {
    CvorGraf* novi1 = (CvorGraf*)malloc(sizeof(CvorGraf));
    if (!novi1) return;
    novi1->cilj = v;
    novi1->tezina = w;
    novi1->sledeci = g->glave[u];
    g->glave[u] = novi1;

    CvorGraf* novi2 = (CvorGraf*)malloc(sizeof(CvorGraf));
    if (!novi2) {
        free(novi1);
        return;
    }
    novi2->cilj = u;
    novi2->tezina = w;
    novi2->sledeci = g->glave[v];
    g->glave[v] = novi2;

    g->brojGrana++;
}

void oslobodiGraf(Graf* g) {
    if (!g) return;
    for (int i = 0; i < g->brojCvorova; i++) {
        CvorGraf* tekuci = g->glave[i];
        while (tekuci) {
            CvorGraf* pom = tekuci;
            tekuci = tekuci->sledeci;
            free(pom);
        }
    }
    free(g->glave);
    free(g);
}


MinAps* napraviAps(int kapacitet) {
    MinAps* h = (MinAps*)malloc(sizeof(MinAps));
    if (!h) return NULL;
    h->kapacitet = kapacitet;
    h->velicina = 0;
    h->niz = (MinApsCvor*)malloc(kapacitet * sizeof(MinApsCvor));
    h->pozicije = (int*)malloc(kapacitet * sizeof(int));
    if (!h->niz || !h->pozicije) {
        free(h->niz); free(h->pozicije); free(h);
        return NULL;
    }
    return h;
}

void zamijeni(MinAps* h, int i, int j) {
    h->pozicije[h->niz[i].cvor] = j;
    h->pozicije[h->niz[j].cvor] = i;

    MinApsCvor temp = h->niz[i];
    h->niz[i] = h->niz[j];
    h->niz[j] = temp;
}

void przesijavanjeNadolje(MinAps* h, int idx) {
    int najmanji = idx;
    int lijevi = 2 * idx + 1;
    int desni = 2 * idx + 2;

    if (lijevi < h->velicina && h->niz[lijevi].udaljenost < h->niz[najmanji].udaljenost)
        najmanji = lijevi;
    if (desni < h->velicina && h->niz[desni].udaljenost < h->niz[najmanji].udaljenost)
        najmanji = desni;

    if (najmanji != idx) {
        zamijeni(h, idx, najmanji);
        przesijavanjeNadolje(h, najmanji);
    }
}

void przesijavanjeNagore(MinAps* h, int idx) {
    while (idx > 0 && h->niz[idx].udaljenost < h->niz[(idx - 1) / 2].udaljenost) {
        zamijeni(h, idx, (idx - 1) / 2);
        idx = (idx - 1) / 2;
    }
}

MinApsCvor skiniMin(MinAps* h) {
    MinApsCvor korijen = h->niz[0];
    MinApsCvor zadnji = h->niz[h->velicina - 1];

    h->niz[0] = zadnji;
    h->pozicije[korijen.cvor] = -1;
    h->pozicije[zadnji.cvor] = 0;

    h->velicina--;
    przesijavanjeNadolje(h, 0);

    return korijen;
}

void smanjiKljuc(MinAps* h, int cvor, int udaljenost) {
    int i = h->pozicije[cvor];
    h->niz[i].udaljenost = udaljenost;
    przesijavanjeNagore(h, i);
}

void oslobodiAps(MinAps* h) {
    if (!h) return;
    free(h->niz);
    free(h->pozicije);
    free(h);
}


int dijkstra(Graf* g, int start, int cilj, int* roditelj) {
    int V = g->brojCvorova;
    int* dist = (int*)malloc(V * sizeof(int));
    if (!dist) return INF;

    MinAps* h = napraviAps(V);
    if (!h) { free(dist); return INF; }

    for (int i = 0; i < V; i++) {
        dist[i] = INF;
        if (roditelj) roditelj[i] = -1;
        h->niz[i].cvor = i;
        h->niz[i].udaljenost = INF;
        h->pozicije[i] = i;
    }

    dist[start] = 0;
    h->niz[start].udaljenost = 0;
    h->velicina = V;
    smanjiKljuc(h, start, 0);

    while (h->velicina > 0) {
        MinApsCvor uCvor = skiniMin(h);
        int u = uCvor.cvor;

        if (u == cilj || uCvor.udaljenost == INF) break;

        for (CvorGraf* tekuci = g->glave[u]; tekuci != NULL; tekuci = tekuci->sledeci) {
            int v = tekuci->cilj;
            int tezina = tekuci->tezina;

            if (h->pozicije[v] != -1 && h->pozicije[v] < h->velicina && dist[u] != INF && dist[u] + tezina < dist[v]) {
                dist[v] = dist[u] + tezina;
                if (roditelj) roditelj[v] = u;
                smanjiKljuc(h, v, dist[v]);
            }
        }
    }

    int rezultat = dist[cilj];
    free(dist);
    oslobodiAps(h);
    return rezultat;
}

void rekurzivniIspis(int* roditelj, int cvor, bool* prvi) {
    if (cvor == -1) return;
    rekurzivniIspis(roditelj, roditelj[cvor], prvi);
    if (*prvi) {
        printf("%d", cvor);
        *prvi = false;
    } else {
        printf(" -> %d", cvor);
    }
}


Graf* kreirajGraf(int V, double d) {
    Graf* g = napraviGraf(V);
    if (!g) return NULL;

    for (int i = 0; i < V - 1; i++) {
        dodajBrzuGranu(g, i, i + 1, rand() % 100 + 1);
    }

    long long maxMogucihGrana = (long long)V * (V - 1) / 2;
    long long ukupanBrojMogucihPreostalih = maxMogucihGrana - (V - 1);
    long long zeljeniBrojGrana = (long long)(maxMogucihGrana * d);
    long long preostaloDodati = zeljeniBrojGrana - (V - 1);

    if (preostaloDodati <= 0) return g;

    Par* sveIvice = (Par*)malloc(ukupanBrojMogucihPreostalih * sizeof(Par));
    if (!sveIvice) return g;

    long long k = 0;
    for (int i = 0; i < V; i++) {
        for (int j = i + 1; j < V; j++) {
            if (j != i + 1) {
                sveIvice[k].u = i;
                sveIvice[k].v = j;
                k++;
            }
        }
    }

    for (long long i = 0; i < preostaloDodati && i < k; i++) {
        long long zamjenaIdx = i + rand() % (k - i);
        Par temp = sveIvice[i];
        sveIvice[i] = sveIvice[zamjenaIdx];
        sveIvice[zamjenaIdx] = temp;

        dodajBrzuGranu(g, sveIvice[i].u, sveIvice[i].v, rand() % 100 + 1);
    }

    free(sveIvice);
    return g;
}


void testVrijeme(Graf* g) {
    printf("  Mjerenja vremena izvrsavanja:\n");
    for (int i = 0; i < 3; i++) {
        int start = rand() % g->brojCvorova;
        int kraj = rand() % g->brojCvorova;

        clock_t pocetak = clock();
        dijkstra(g, start, kraj, NULL);
        clock_t krajVrijeme = clock();

        double vrijeme_ms = ((double)(krajVrijeme - pocetak)) / CLOCKS_PER_SEC * 1000.0;
        printf("    - Test %d (%d -> %d): %.3f ms\n", i + 1, start, kraj, vrijeme_ms);
    }
}


int main() {
    srand((unsigned int)time(NULL));

    int cvorovi[] = {500, 2500, 7500};
    double gustine[] = {0.3, 0.6, 0.8};

    Graf* grafovi[9];
    int k = 0;

    printf(" GENERISANJE GRAFOVA I TESTIRANJE \n\n");

    for (int i = 0; i < 3; i++) {
        for (int j = 0; j < 3; j++) {
            printf("Graf %d: |V| = %d, Gustina = %.1f\n", k + 1, cvorovi[i], gustine[j]);
            grafovi[k] = kreirajGraf(cvorovi[i], gustine[j]);

            testVrijeme(grafovi[k]);
            printf("\n");

            k++;
        }
    }


    int izbor;
    while (1) {
        printf("Izaberite graf (1-9, 0 za izlaz): ");
        if (scanf("%d", &izbor) != 1 || izbor == 0) break;

        if (izbor < 1 || izbor > 9) {
            printf("Nevazeci graf!\n");
            continue;
        }

        Graf* g = grafovi[izbor - 1];

        int start, kraj, brojUsputnih;
        printf("Pocetni cvor: ");
        scanf("%d", &start);
        printf("Krajnji cvor: ");
        scanf("%d", &kraj);
        printf("Broj usputnih tacaka: ");
        scanf("%d", &brojUsputnih);

        int* tacke = (int*)malloc((brojUsputnih + 2) * sizeof(int));
        tacke[0] = start;
        for (int i = 1; i <= brojUsputnih; i++) {
            printf("Usputna tacka %d: ", i);
            scanf("%d", &tacke[i]);
        }
        tacke[brojUsputnih + 1] = kraj;

        clock_t pocetak = clock();

        int ukupnaUdaljenostKrozSve = 0;
        bool moguce = true;

        int* roditelj = (int*)malloc(g->brojCvorova * sizeof(int));

        printf("Put: ");
        bool prviIspis = true;

        for (int i = 0; i <= brojUsputnih; i++) {
            int d = dijkstra(g, tacke[i], tacke[i + 1], roditelj);
            if (d == INF) {
                moguce = false;
                break;
            }
            ukupnaUdaljenostKrozSve += d;

            if (i > 0) {
                int trenutni = roditelj[tacke[i + 1]];
                int* tempPut = (int*)malloc(g->brojCvorova * sizeof(int));
                int len = 0;
                while (trenutni != -1 && trenutni != tacke[i]) {
                    tempPut[len++] = trenutni;
                    trenutni = roditelj[trenutni];
                }
                for (int j = len - 1; j >= 0; j--) {
                    printf(" -> %d", tempPut[j]);
                }
                printf(" -> %d", tacke[i + 1]);
                free(tempPut);
            } else {
                rekurzivniIspis(roditelj, tacke[i + 1], &prviIspis);
            }
        }

        clock_t krajVrijeme = clock();
        double vrijeme_ms = ((double)(krajVrijeme - pocetak)) / CLOCKS_PER_SEC * 1000.0;

        printf("\n");
        if (moguce) {
            int direktnaUdaljenost = dijkstra(g, start, kraj, NULL);
            printf("Ukupna udaljenost: %d\n", direktnaUdaljenost);
            printf("Ukupna udaljenost kroz sve tacke: %d\n", ukupnaUdaljenostKrozSve);
        } else {
            printf("Put ne postoji!\n");
        }
        printf("Vrijeme izvrsavanja: %.2f ms\n\n", vrijeme_ms);

        free(tacke);
        free(roditelj);
    }

    for (int i = 0; i < 9; i++) {
        oslobodiGraf(grafovi[i]);
    }

    return 0;
}
