/*
 * k-means with the Hartigan-Wong algorithm (Hartigan and Wong 1979, Applied Statistics 28,
 * Algorithm AS 136), the default algorithm of stats::kmeans(), written in C for psfplus.
 *
 * The steps follow AS 136: each point is assigned to its closest centre, then the optimal
 * transfer and quick transfer stages are repeated until no point moves. All the random starts
 * of one call are run here, in parallel with OpenMP when it is available, and the start with
 * the smallest total within-cluster sum of squares is kept, as in stats::kmeans().
 *
 * Steps and the values stored in ncp and live are counted from 1, as in AS 136. Clusters and
 * points are counted from 0. The data (m x n) and the centres (k x n) are stored by column.
 */

#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <limits.h>
#ifdef _OPENMP
#include <omp.h>
#endif

#define BIG 1.0e30
#define AX(i, j) a[(i) + (size_t) (j) * m]
#define CX(l, j) c[(l) + (size_t) (j) * k]

/* Moves point i from cluster l1 to cluster l2 and updates the centres and the counters. */
static void move_point(const double *a, int m, int n, double *c, int k, int i, int l1, int l2,
                       int *ic1, int *ic2, int *nc, double *an1, double *an2)
{
    double al1 = nc[l1], alw = al1 - 1.0, al2 = nc[l2], alt = al2 + 1.0;
    for (int j = 0; j < n; j++) {
        CX(l1, j) = (CX(l1, j) * al1 - AX(i, j)) / alw;
        CX(l2, j) = (CX(l2, j) * al2 + AX(i, j)) / alt;
    }
    nc[l1]--;
    nc[l2]++;
    an2[l1] = alw / al1;
    an1[l1] = (alw > 1.0) ? alw / (alw - 1.0) : BIG;
    an1[l2] = alt / al2;
    an2[l2] = alt / (alt + 1.0);
    ic1[i] = l2;
    ic2[i] = l1;
}

/* Optimal transfer stage. Each point is moved, if necessary, to the cluster that gives the
 * largest decrease of the within-cluster sum of squares. In this stage ncp[l] is the step at
 * which cluster l was last updated. */
static void optra(const double *a, int m, int n, double *c, int k, int *ic1, int *ic2, int *nc,
                  double *an1, double *an2, int *ncp, double *d, int *itran, int *live, int *indx)
{
    for (int l = 0; l < k; l++)
        if (itran[l] == 1) live[l] = m + 1;

    for (int i = 0; i < m; i++) {
        int step = i + 1;
        (*indx)++;
        int l1 = ic1[i];
        /* A point that is the only member of its cluster is not moved. */
        if (nc[l1] != 1) {
            /* If l1 was updated in this stage, the distance of point i to l1 is computed again. */
            if (ncp[l1] != 0) {
                double de = 0.0;
                for (int j = 0; j < n; j++) {
                    double df = AX(i, j) - CX(l1, j);
                    de += df * df;
                }
                d[i] = de * an1[l1];
            }
            /* Find the cluster with the smallest r2. */
            int l2 = ic2[i], ll = l2;
            double da = 0.0;
            for (int j = 0; j < n; j++) {
                double db = AX(i, j) - CX(l2, j);
                da += db * db;
            }
            double r2 = da * an2[l2];
            for (int l = 0; l < k; l++) {
                /* If step >= live[l1], cluster l1 is not in the live set, and only the clusters
                 * in the live set are considered. Otherwise all the clusters are considered. */
                if ((step >= live[l1] && step >= live[l]) || l == l1 || l == ll) continue;
                double rr = r2 / an2[l];
                double dc = 0.0;
                int j;
                for (j = 0; j < n; j++) {
                    double dd = AX(i, j) - CX(l, j);
                    dc += dd * dd;
                    if (dc >= rr) break;
                }
                if (j < n) continue;
                r2 = dc * an2[l];
                l2 = l;
            }
            if (r2 >= d[i]) {
                /* No move is needed, l2 is the new second closest cluster. */
                ic2[i] = l2;
            } else {
                *indx = 0;
                live[l1] = m + step;
                live[l2] = m + step;
                ncp[l1] = step;
                ncp[l2] = step;
                move_point(a, m, n, c, k, i, l1, l2, ic1, ic2, nc, an1, an2);
            }
        }
        if (*indx == m) return;
    }
    /* itran is set to 0 before the quick transfer stage, and live is decreased by m before
     * the next optimal transfer stage. */
    for (int l = 0; l < k; l++) {
        itran[l] = 0;
        live[l] -= m;
    }
}

/* Quick transfer stage. Each point is moved, if necessary, to its second closest cluster.
 * In this stage ncp[l] is the step at which cluster l was last updated plus m. The stage
 * stops when no point moved in the last m steps, or after imaxqtr steps (imaxqtr is then
 * set to -1, as in stats::kmeans()). */
static void qtran(const double *a, int m, int n, double *c, int k, int *ic1, int *ic2, int *nc,
                  double *an1, double *an2, int *ncp, double *d, int *itran, int *indx, int *imaxqtr)
{
    int icoun = 0, istep = 0;
    for (;;) {
        for (int i = 0; i < m; i++) {
            icoun++;
            istep++;
            if (istep >= *imaxqtr) {
                *imaxqtr = -1;
                return;
            }
            int l1 = ic1[i], l2 = ic2[i];
            if (nc[l1] != 1) {
                /* If istep > ncp[l1], the distance of point i to l1 is up to date. If l1 was
                 * updated exactly m steps ago, the distance is computed again. */
                if (istep <= ncp[l1]) {
                    double da = 0.0;
                    for (int j = 0; j < n; j++) {
                        double db = AX(i, j) - CX(l1, j);
                        da += db * db;
                    }
                    d[i] = da * an1[l1];
                }
                /* If istep >= ncp[l1] and istep >= ncp[l2], point i is not moved at this step. */
                if (istep < ncp[l1] || istep < ncp[l2]) {
                    double r2 = d[i] / an2[l2];
                    double dd = 0.0;
                    int j;
                    for (j = 0; j < n; j++) {
                        double de = AX(i, j) - CX(l2, j);
                        dd += de * de;
                        if (dd >= r2) break;
                    }
                    if (j == n) {
                        icoun = 0;
                        *indx = 0;
                        itran[l1] = 1;
                        itran[l2] = 1;
                        ncp[l1] = istep + m;
                        ncp[l2] = istep + m;
                        move_point(a, m, n, c, k, i, l1, l2, ic1, ic2, nc, an1, an2);
                    }
                }
            }
            if (icoun == m) return;
        }
    }
}

/* One start of the Hartigan-Wong algorithm. c holds the starting centres on input and the
 * final centres on output. On output, iter is the number of iterations (iter + 1 if the
 * algorithm did not converge) and ifault is 0 (no fault), 1 (empty cluster), 2 (no
 * convergence), 3 (k is not between 2 and m - 1) or 4 (quick transfer step limit). */
static void kmns(const double *a, int m, int n, double *c, int k, int *ic1, int *ic2, int *nc,
                 double *an1, double *an2, int *ncp, double *d, int *itran, int *live,
                 int *iter, double *wss, int *ifault, int imaxqtr)
{
    *ifault = 3;
    if (k <= 1 || k >= m) return;

    /* Find the two closest centres of each point and assign the point to the closest one. */
    for (int i = 0; i < m; i++) {
        double dt[2];
        ic1[i] = 0;
        ic2[i] = 1;
        for (int il = 0; il < 2; il++) {
            dt[il] = 0.0;
            for (int j = 0; j < n; j++) {
                double da = AX(i, j) - CX(il, j);
                dt[il] += da * da;
            }
        }
        if (dt[0] > dt[1]) {
            ic1[i] = 1;
            ic2[i] = 0;
            double tmp = dt[0];
            dt[0] = dt[1];
            dt[1] = tmp;
        }
        for (int l = 2; l < k; l++) {
            double db = 0.0;
            int j;
            for (j = 0; j < n; j++) {
                double dc = AX(i, j) - CX(l, j);
                db += dc * dc;
                if (db >= dt[1]) break;
            }
            if (j < n) continue;
            if (db < dt[0]) {
                dt[1] = dt[0];
                ic2[i] = ic1[i];
                dt[0] = db;
                ic1[i] = l;
            } else {
                dt[1] = db;
                ic2[i] = l;
            }
        }
    }

    /* Each centre becomes the mean of its points. */
    for (int l = 0; l < k; l++) {
        nc[l] = 0;
        for (int j = 0; j < n; j++) CX(l, j) = 0.0;
    }
    for (int i = 0; i < m; i++) {
        int l = ic1[i];
        nc[l]++;
        for (int j = 0; j < n; j++) CX(l, j) += AX(i, j);
    }
    *ifault = 1;
    for (int l = 0; l < k; l++)
        if (nc[l] == 0) return;
    *ifault = 0;
    for (int l = 0; l < k; l++) {
        double aa = nc[l];
        for (int j = 0; j < n; j++) CX(l, j) /= aa;
        an2[l] = aa / (aa + 1.0);
        an1[l] = (aa > 1.0) ? aa / (aa - 1.0) : BIG;
        itran[l] = 1;
        ncp[l] = -1;
    }

    int indx = 0, ij;
    for (ij = 1; ij <= *iter; ij++) {
        optra(a, m, n, c, k, ic1, ic2, nc, an1, an2, ncp, d, itran, live, &indx);
        /* Stop if no point moved in the last m optimal transfer steps. */
        if (indx == m) break;
        qtran(a, m, n, c, k, ic1, ic2, nc, an1, an2, ncp, d, itran, &indx, &imaxqtr);
        if (imaxqtr < 0) {
            *ifault = 4;
            break;
        }
        /* With two clusters the optimal transfer stage is not needed again. */
        if (k == 2) break;
        for (int l = 0; l < k; l++) ncp[l] = 0;
    }
    if (ij > *iter) *ifault = 2;
    *iter = ij;

    /* Final centres and within-cluster sums of squares. */
    for (int l = 0; l < k; l++) {
        wss[l] = 0.0;
        for (int j = 0; j < n; j++) CX(l, j) = 0.0;
    }
    for (int i = 0; i < m; i++) {
        int ii = ic1[i];
        for (int j = 0; j < n; j++) CX(ii, j) += AX(i, j);
    }
    for (int j = 0; j < n; j++) {
        for (int l = 0; l < k; l++) CX(l, j) /= (double) nc[l];
        for (int i = 0; i < m; i++) {
            int ii = ic1[i];
            double da = AX(i, j) - CX(ii, j);
            wss[ii] += da * da;
        }
    }
}

/*
 * Runs the Hartigan-Wong algorithm from several starts and keeps the best one.
 * x: data (m x n). cn: candidate centres (mm x n). idx: k x nstart matrix of row numbers of cn
 * (from 1), one column per start. iter_max: maximum number of iterations. nthreads: threads.
 * Returns a list with the clusters (from 1), the centres and the within-cluster sums of squares
 * of the best start, its number, and the number of iterations and the fault code of every start.
 */
SEXP psf_kmeans_hw(SEXP x_, SEXP cn_, SEXP idx_, SEXP iter_max_, SEXP nthreads_)
{
    int m = Rf_nrows(x_), n = Rf_ncols(x_), mm = Rf_nrows(cn_);
    int k = Rf_nrows(idx_), nstart = Rf_ncols(idx_);
    int iter_max = Rf_asInteger(iter_max_), nthreads = Rf_asInteger(nthreads_);
    if (!Rf_isReal(x_) || !Rf_isReal(cn_) || !Rf_isInteger(idx_))
        Rf_error("x and cn must be double matrices and idx an integer matrix");
    if (Rf_ncols(cn_) != n || nstart < 1 || k < 1)
        Rf_error("invalid dimensions");
    if (nthreads < 1 || nthreads == NA_INTEGER) nthreads = 1;
    const double *a = REAL(x_), *cn = REAL(cn_);
    const int *idx = INTEGER(idx_);
    for (R_xlen_t q = 0; q < XLENGTH(idx_); q++)
        if (idx[q] < 1 || idx[q] > mm) Rf_error("idx out of range");
    double qmax = 50.0 * m;
    int imaxqtr = (qmax > INT_MAX) ? INT_MAX : (int) qmax;

    size_t sm = (size_t) m, sk = (size_t) k, skn = sk * (size_t) n, ns = (size_t) nstart;
    double *cen = (double *) R_alloc(ns * skn, sizeof(double));
    double *d = (double *) R_alloc(ns * sm, sizeof(double));
    double *an1 = (double *) R_alloc(ns * sk, sizeof(double));
    double *an2 = (double *) R_alloc(ns * sk, sizeof(double));
    double *wss = (double *) R_alloc(ns * sk, sizeof(double));
    int *ic1 = (int *) R_alloc(ns * sm, sizeof(int));
    int *ic2 = (int *) R_alloc(ns * sm, sizeof(int));
    int *nc = (int *) R_alloc(ns * sk, sizeof(int));
    int *ncp = (int *) R_alloc(ns * sk, sizeof(int));
    int *itran = (int *) R_alloc(ns * sk, sizeof(int));
    int *live = (int *) R_alloc(ns * sk, sizeof(int));
    int *iters = (int *) R_alloc(ns, sizeof(int));
    int *faults = (int *) R_alloc(ns, sizeof(int));

    for (size_t s = 0; s < ns; s++) {
        iters[s] = iter_max;
        faults[s] = 0;
        for (size_t l = 0; l < sk; l++) {
            wss[s * sk + l] = 0.0;
            size_t r = (size_t) idx[l + s * sk] - 1;
            for (int j = 0; j < n; j++)
                cen[s * skn + l + (size_t) j * sk] = cn[r + (size_t) j * mm];
        }
    }

#ifdef _OPENMP
#pragma omp parallel for num_threads(nthreads) schedule(dynamic)
#endif
    for (int s = 0; s < nstart; s++) {
        size_t o = (size_t) s;
        kmns(a, m, n, cen + o * skn, k, ic1 + o * sm, ic2 + o * sm, nc + o * sk, an1 + o * sk,
             an2 + o * sk, ncp + o * sk, d + o * sm, itran + o * sk, live + o * sk, iters + o,
             wss + o * sk, faults + o, imaxqtr);
    }

    /* The start with the smallest total within-cluster sum of squares, the first one in a tie,
     * as in stats::kmeans(). The total is summed in long double, as sum() does in R. Starts with
     * an empty cluster or an invalid k are skipped, the R code raises the error for them. */
    int best = -1;
    double best_tot = 0.0;
    for (int s = 0; s < nstart; s++) {
        if (faults[s] == 1 || faults[s] == 3) continue;
        long double t = 0.0;
        for (size_t l = 0; l < sk; l++) t += wss[(size_t) s * sk + l];
        double tot = (double) t;
        if (best < 0 || tot < best_tot) {
            best = s;
            best_tot = tot;
        }
    }
    if (best < 0) best = 0;

    const char *names[] = {"cluster", "centers", "withinss", "best", "iters", "ifaults", ""};
    SEXP res = PROTECT(Rf_mkNamed(VECSXP, names));
    SEXP cluster = PROTECT(Rf_allocVector(INTSXP, m));
    SEXP centers = PROTECT(Rf_allocMatrix(REALSXP, k, n));
    SEXP withinss = PROTECT(Rf_allocVector(REALSXP, k));
    SEXP it = PROTECT(Rf_allocVector(INTSXP, nstart));
    SEXP fa = PROTECT(Rf_allocVector(INTSXP, nstart));
    size_t b = (size_t) best;
    for (int i = 0; i < m; i++) INTEGER(cluster)[i] = ic1[b * sm + i] + 1;
    for (size_t q = 0; q < skn; q++) REAL(centers)[q] = cen[b * skn + q];
    for (size_t l = 0; l < sk; l++) REAL(withinss)[l] = wss[b * sk + l];
    for (int s = 0; s < nstart; s++) {
        INTEGER(it)[s] = iters[s];
        INTEGER(fa)[s] = faults[s];
    }
    SET_VECTOR_ELT(res, 0, cluster);
    SET_VECTOR_ELT(res, 1, centers);
    SET_VECTOR_ELT(res, 2, withinss);
    SET_VECTOR_ELT(res, 3, Rf_ScalarInteger(best + 1));
    SET_VECTOR_ELT(res, 4, it);
    SET_VECTOR_ELT(res, 5, fa);
    UNPROTECT(6);
    return res;
}
