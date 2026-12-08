#include <stdio.h>
#include <stdlib.h>
#include <limits.h>
#include <time.h>
#include <math.h>
#include <sys/time.h>

#define K 1000
#define UMBRAL 500.0
#define PESO_MAX 1000
#define INFINITO INT_MAX            /* de <limits.h> */

/* Tipos de datos del enunciado */

typedef int ** matriz;

typedef struct nodo {               /* nodo de una lista de adyacencia */
    int vertice;
    int peso;
    struct nodo *sig;
} nodo;
typedef nodo ** listas;             /* listas[v]: adyacentes de v */

typedef struct {
    int u, v, peso;
} arista;

typedef struct {
    int ultimo;                     /* -1 si el monticulo esta vacio */
    int tamMax;
    arista *vector;
} monticulo;

/* Monticulo de minimos de aristas (figura 1 del enunciado) */

void inicializarMonticulo(monticulo *m, int tamMax) {     /* vacio */
    m->ultimo = -1;
    m->tamMax = tamMax;
    m->vector = malloc(tamMax * sizeof(arista));
}

void liberarMonticulo(monticulo *m) {
    free(m->vector);
    m->vector = NULL;
    m->ultimo = -1;
}

int monticuloVacio(monticulo *m) {
    return m->ultimo == -1;
}

static void intercambiar(arista *a, arista *b) {
    arista tmp = *a;
    *a = *b;
    *b = tmp;
}

static void flotar(monticulo *m, int i) {
    while (i > 0 && m->vector[(i - 1) / 2].peso > m->vector[i].peso) {
        intercambiar(&m->vector[(i - 1) / 2], &m->vector[i]);
        i = (i - 1) / 2;
    }
}

/* Hundir de teoria, para minimos y con el vector empezando en 0:
 * los hijos de i son 2i+1 y 2i+2 */
static void hundir(monticulo *m, int i) {
    int hijoIzq, hijoDer, j;

    do {
        hijoIzq = 2 * i + 1;
        hijoDer = 2 * i + 2;
        j = i;
        if (hijoDer <= m->ultimo &&
            m->vector[hijoDer].peso < m->vector[i].peso)
            i = hijoDer;
        if (hijoIzq <= m->ultimo &&
            m->vector[hijoIzq].peso < m->vector[i].peso)
            i = hijoIzq;
        intercambiar(&m->vector[j], &m->vector[i]);
    } while (j != i);
}

void insertar(arista x, monticulo *m) {
    if (m->ultimo == m->tamMax - 1) {
        fprintf(stderr, "Error: monticulo lleno\n");
        exit(EXIT_FAILURE);
    }
    m->ultimo++;
    m->vector[m->ultimo] = x;
    flotar(m, m->ultimo);
}

arista eliminarMin(monticulo *m) {
    arista x;

    if (monticuloVacio(m)) {
        fprintf(stderr, "Error: monticulo vacio\n");
        exit(EXIT_FAILURE);
    }
    x = m->vector[0];
    m->vector[0] = m->vector[m->ultimo];
    m->ultimo--;
    if (m->ultimo >= 0)
        hundir(m, 0);
    return x;
}

/* Matriz de adyacencia y grafos aleatorios (figura 2 del enunciado) */

matriz crearMatriz(int n) {
    int i;
    matriz aux;

    if ((aux = malloc(n * sizeof(int *))) == NULL)
        return NULL;
    for (i = 0; i < n; i++)
        if ((aux[i] = malloc(n * sizeof(int))) == NULL)
            return NULL;
    return aux;
}

void liberarMatriz(matriz m, int n) {
    int i;

    for (i = 0; i < n; i++)
        free(m[i]);
    free(m);
}

/* Matriz de adyacencia de un grafo dado por su lista de aristas */
void iniMatrizAristas(matriz m, int n, int numAristas, int aristas[][3]) {
    int i, j;

    for (i = 0; i < n; i++)
        for (j = 0; j < n; j++)
            m[i][j] = (i == j) ? 0 : INFINITO;
    for (i = 0; i < numAristas; i++)
        m[aristas[i][0]][aristas[i][1]] = m[aristas[i][1]][aristas[i][0]] =
            aristas[i][2];
}

/* Grafo completo con pesos en [1..PESO_MAX]. Devuelve el n. de aristas */
int iniGrafoDenso(matriz m, int n) {
    int i, j;

    for (i = 0; i < n; i++) {
        m[i][i] = 0;
        for (j = i + 1; j < n; j++)
            m[i][j] = m[j][i] = rand() % PESO_MAX + 1;
    }
    return n * (n - 1) / 2;
}

/* Grafo conexo con k*n aristas: un arbol aleatorio mas aristas
 * aleatorias. Devuelve el numero de aristas */
int iniGrafoDisperso(matriz m, int n, int k) {
    int i, j, u, v, numAristas = 0, maxAristas = n * (n - 1) / 2;

    for (i = 0; i < n; i++)
        for (j = 0; j < n; j++)
            m[i][j] = (i == j) ? 0 : INFINITO;
    for (v = 1; v < n; v++) {
        u = rand() % v;
        m[u][v] = m[v][u] = rand() % PESO_MAX + 1;
        numAristas++;
    }
    if (k * n < maxAristas)
        maxAristas = k * n;
    while (numAristas < maxAristas) {
        u = rand() % n;
        v = rand() % n;
        if (u != v && m[u][v] == INFINITO) {
            m[u][v] = m[v][u] = rand() % PESO_MAX + 1;
            numAristas++;
        }
    }
    return numAristas;
}

/* Ej1: listas de adyacencia */

/* Por cada casilla m[i][j] con arista se crea un nodo {j, peso} y se
 * mete al principio de la lista i. Se recorre j de n-1 a 0 para que
 * cada lista quede ordenada de menor a mayor vertice. */
listas matrizAListas(matriz m, int n) {
    int i, j;
    listas l;
    nodo *nuevo;

    l = malloc(n * sizeof(nodo *));
    if (l == NULL) {
        fprintf(stderr, "Error reservando memoria.\n");
        exit(EXIT_FAILURE);
    }
    for (i = 0; i < n; i++) {
        l[i] = NULL;                       /* lista vacia */
        for (j = n - 1; j >= 0; j--) {
            if (i != j && m[i][j] != INFINITO) {
                nuevo = malloc(sizeof(nodo));
                if (nuevo == NULL) {
                    fprintf(stderr, "Error reservando memoria.\n");
                    exit(EXIT_FAILURE);
                }
                nuevo->vertice = j;
                nuevo->peso = m[i][j];
                nuevo->sig = l[i];         /* insertar al principio */
                l[i] = nuevo;
            }
        }
    }
    return l;
}

/* Un free por cada nodo de cada lista y otro para el vector de listas */
void liberarListas(listas l, int n) {
    int i;
    nodo *actual, *siguiente;

    for (i = 0; i < n; i++) {
        actual = l[i];
        while (actual != NULL) {
            siguiente = actual->sig;
            free(actual);
            actual = siguiente;
        }
    }
    free(l);
}

/* Ej1: algoritmo de Prim con listas y monticulo */

/* Mete en el monticulo las aristas (v, w, p) con w fuera del arbol */
static void insertarAdyacentes(listas l, int v, int enB[], monticulo *M) {
    nodo *p;
    arista a;

    for (p = l[v]; p != NULL; p = p->sig) {
        if (!enB[p->vertice]) {
            a.u = v;
            a.v = p->vertice;
            a.peso = p->peso;
            insertar(a, M);
        }
    }
}

void primListas(listas l, int n, int numAristas, arista arbol[]) {
    monticulo M;
    int *enB;
    int i, numT;
    arista a;

    enB = malloc(n * sizeof(int));
    inicializarMonticulo(&M, numAristas);
    for (i = 1; i < n; i++)
        enB[i] = 0;
    enB[0] = 1;                             /* B := {0} */
    insertarAdyacentes(l, 0, enB, &M);
    numT = 0;
    while (numT < n - 1) {                  /* bucle voraz */
        a = eliminarMin(&M);                /* a = (u, v, peso) */
        if (!enB[a.v]) {
            enB[a.v] = 1;                   /* anadir v a B */
            arbol[numT] = a;                /* T := T U {a} */
            numT++;
            insertarAdyacentes(l, a.v, enB, &M);
        }
    }
    liberarMonticulo(&M);
    free(enB);
}

/* Ej2: validacion del correcto funcionamiento */

void listarArbol(arista arbol[], int numAristas) {
    int i, peso;

    peso = 0;
    printf("    ");
    for (i = 0; i < numAristas; i++) {
        printf("(%d,%d,%d) ", arbol[i].u, arbol[i].v, arbol[i].peso);
        peso += arbol[i].peso;
    }
    printf("  peso: %d\n", peso);
}

/* Inserta n pesos y comprueba que eliminarMin los saca ordenados */
int monticuloOrdena(int pesos[], int n, int mostrar) {
    monticulo M;
    arista a;
    int i, anterior, ordenado;

    inicializarMonticulo(&M, n);
    for (i = 0; i < n; i++) {
        a.u = 0;
        a.v = 0;
        a.peso = pesos[i];
        insertar(a, &M);
    }
    anterior = -1;
    ordenado = 1;
    while (!monticuloVacio(&M)) {
        a = eliminarMin(&M);
        if (mostrar)
            printf("%d ", a.peso);
        if (a.peso < anterior)
            ordenado = 0;
        anterior = a.peso;
    }
    liberarMonticulo(&M);
    return ordenado;
}

void testMonticulo(void) {
    int pesos[10] = {5, 3, 8, 1, 9, 2, 7, 3, 6, 4};
    int grande[1000];
    int i;

    printf("Monticulo con 5 3 8 1 9 2 7 3 6 4\n");
    printf("extrayendo...\n");
    printf("%s\n", monticuloOrdena(pesos, 10, 1) ? "\nsale ordenado"
                                                    : "\nERROR");
    for (i = 0; i < 1000; i++)
        grande[i] = rand() % PESO_MAX + 1;
    printf("Monticulo con 1000 pesos aleatorios: %s\n\n",
           monticuloOrdena(grande, 1000, 0) ? "sale ordenado" : "ERROR");
}

void testPrim(const char *nombre, int n, int numAristas,
              int aristas[][3]) {
    matriz m;
    listas l;
    arista *arbol;

    m = crearMatriz(n);
    arbol = malloc((n - 1) * sizeof(arista));
    iniMatrizAristas(m, n, numAristas, aristas);
    l = matrizAListas(m, n);
    printf("%s\n  Prim con listas y monticulo:\n", nombre);
    primListas(l, n, numAristas, arbol);
    listarArbol(arbol, n - 1);
    free(arbol);
    liberarListas(l, n);
    liberarMatriz(m, n);
}

void test(void) {
    int e1[12][3] = {{0, 1, 1}, {1, 2, 2}, {3, 4, 3}, {5, 6, 3},
                     {0, 3, 4}, {1, 4, 4}, {3, 6, 4}, {2, 4, 5},
                     {1, 3, 6}, {2, 5, 6}, {4, 6, 7}, {4, 5, 8}};
    int e2[10][3] = {{0, 1, 1}, {0, 2, 8}, {0, 3, 4}, {0, 4, 7},
                     {1, 2, 2}, {1, 3, 6}, {1, 4, 5}, {2, 3, 9},
                     {2, 4, 5}, {3, 4, 3}};

    testMonticulo();
    testPrim("Ejemplo 1 (peso esperado: 17)", 7, 12, e1);
    testPrim("Ejemplo 2 (peso esperado: 10)", 5, 10, e2);
}

void ej2(void) {
    printf("\n=== Ej2: validacion ===\n");
    test();
}

/* Ej3 y Ej4: medicion de tiempos y complejidad empirica */

void inicializar_semilla(void) {
    srand((unsigned int) time(NULL));
}

double microsegundos(void) {
    struct timeval t;

    if (gettimeofday(&t, NULL) < 0)
        return 0.0;
    return t.tv_sec * 1000000.0 + t.tv_usec;
}

/* Genera un grafo aleatorio y devuelve sus listas (sin la matriz) */
listas crearGrafo(int n, int denso, int *numAristas) {
    matriz m;
    listas l;

    m = crearMatriz(n);
    if (m == NULL) {
        fprintf(stderr, "Error reservando memoria.\n");
        exit(EXIT_FAILURE);
    }
    if (denso)
        *numAristas = iniGrafoDenso(m, n);
    else
        *numAristas = iniGrafoDisperso(m, n, 4);     /* m = 4n */
    l = matrizAListas(m, n);
    liberarMatriz(m, n);
    return l;
}

/* Solo se mide primListas: el grafo ya esta creado y no cambia, por eso
 * en el bucle de K repeticiones no hay nada que restar */
double medir_tiempo(listas l, int n, int numAristas, int *k) {
    arista *arbol;
    double ta, tb, t;
    int i;

    arbol = malloc((n - 1) * sizeof(arista));
    primListas(l, n, numAristas, arbol);            /* Calentamiento */
    ta = microsegundos();
    primListas(l, n, numAristas, arbol);
    tb = microsegundos();
    t = tb - ta;
    *k = 0;
    if (t < UMBRAL) {
        *k = 1;
        ta = microsegundos();
        for (i = 0; i < K; i++)
            primListas(l, n, numAristas, arbol);
        tb = microsegundos();
        t = (tb - ta) / K;
    }
    free(arbol);
    return t;
}

void tablaPrim(int denso, int nIni, int nFin) {
    listas l;
    int n, k, numAristas;
    double t, ln;

    if (denso)
        printf("\nGrafos densos (m = n(n-1)/2)\n%10s %13s %14s %14s %16s\n",
               "n", "t(n)", "t/n^1.8", "t/n^2", "t/(n^2*ln(n))");
    else
        printf("\nGrafos dispersos (m = 4n)\n%10s %13s %14s %14s %14s\n",
               "n", "t(n)", "t/n", "t/(n*ln(n))", "t/n^1.2");
    for (n = nIni; n <= nFin; n *= 2) {
        l = crearGrafo(n, denso, &numAristas);
        t = medir_tiempo(l, n, numAristas, &k);
        ln = log((double) n);
        if (denso)
            printf("%c %8d %12.3f %14.8f %14.8f %16.8f\n", k ? '*' : ' ',
                   n, t, t / pow(n, 1.8), t / pow(n, 2.0),
                   t / (pow(n, 2.0) * ln));
        else
            printf("%c %8d %12.3f %14.8f %14.8f %14.8f\n", k ? '*' : ' ',
                   n, t, t / n, t / (n * ln), t / pow(n, 1.2));
        liberarListas(l, n);
    }
    printf("(*) tiempo promedio de K = %d ejecuciones\n", K);
}

void ej3(void) {
    printf("\n=== Ej3 y Ej4: tiempos (microsegundos) y cotas ===\n");
    tablaPrim(1, 250, 8000);
    tablaPrim(0, 500, 32000);
}

/* Programa principal: cada ejercicio se ejecuta desde su propia funcion */

int main(void) {
    inicializar_semilla();
    ej2();
    ej3();
    return EXIT_SUCCESS;
}