"""Second calculation of the main results, in Python, from the raw data.

It shares no code with the R analysis. It reads the raw CSV file, the saved split and the saved
folds, calculates everything again and compares the values with the R result tables.
The final models are not scored in a new way: the test numbers are the ones already published.

Usage: python tests/independent/recalculate.py      (needs numpy, pandas, scipy, scikit-learn)
"""
import os
import re
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

os.environ.setdefault("OPENBLAS_NUM_THREADS", "2")  # Three models run side by side further down.
import numpy as np
import pandas as pd
from scipy import optimize, stats
from sklearn import metrics as skm

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "outputs"
rows = []


def check(area, quantity, reported, again, tolerance=1e-6):
    reported, again = float(reported), float(again)
    gap = abs(reported - again)
    if quantity.endswith("p_value") or " p adjusted" in quantity or quantity.endswith(": p"):
        # Very small p-values: compare their size on the log scale. Below 1e-300 both are zero.
        small = [np.log10(max(v, 1e-300)) for v in (reported, again)]
        same = abs(small[0] - small[1]) <= 1e-3
    else:
        same = gap <= tolerance * abs(reported) + 1e-12
    rows.append((area, quantity, reported, again, gap, tolerance, bool(same)))


def table(path):
    return pd.read_csv(OUT / path)


# Data ---------------------------------------------------------------------------------------------
raw = pd.read_csv(ROOT / "data/raw/student_exam_performance.csv", dtype=str, keep_default_na=False)
raw = raw.apply(lambda c: c.str.strip()).replace("", np.nan)
full = raw.copy()
for name in full.columns:
    number = pd.to_numeric(full[name], errors="coerce")
    if number.notna().sum() == full[name].notna().sum():
        full[name] = number
under = full[full.education_level == "Undergraduate"].reset_index(drop=True)
cohort = table("data_quality/cohort_summary.csv").set_index("cohort")
missing = table("data_quality/missingness.csv").set_index(["cohort", "variable"])
suspicious = table("data_quality/suspicious_values.csv").n.tolist()


def column(frame, *words):
    return next(c for c in frame.columns if all(w in c.lower() for w in words))


for label, d in (("full", full), ("undergraduate", under)):
    r = cohort.loc[label]
    check("data", f"{label}: records", r[column(cohort, "row")], len(d))
    check("data", f"{label}: failed", r[column(cohort, "fail")], (d.pass_status == "Fail").sum())
    check("data", f"{label}: repeated records", 0, d.duplicated().sum())
    check("data", f"{label}: repeated student numbers", 0, d.student_id.duplicated().sum())
    count = column(missing, "n_missing") if any("n_missing" in c for c in missing) else column(missing, "missing")
    for name in d.columns:
        check("data", f"{label}: missing {name}", missing.loc[(label, name), count], d[name].isna().sum())
check("data", "undergraduate: age below 18", suspicious[0], (under.age < 18).sum())
check("data", "undergraduate: stress level 10", suspicious[1], (under.stress_level == 10).sum())
check("data", "pass rule broken", 0, ((full.exam_score >= 50) != (full.pass_status == "Pass")).sum())
check("data", "more correct than attempted", 0, (full.questions_correct > full.questions_attempted).sum())

split = table("models/split_manifest.csv").set_index("student_id").partition.reindex(under.student_id)
folds = table("models/fold_manifest.csv").set_index("student_id").fold
check("data", "records in exactly one part", len(under), split.notna().sum())


# Hypothesis tests ---------------------------------------------------------------------------------
def dummies(v):
    v = pd.Series(v).astype("category").cat.remove_unused_categories()
    return pd.get_dummies(v, drop_first=True).to_numpy(float)


def design(*parts):
    return np.column_stack([np.ones(len(parts[0]))] + list(parts))


def rss(X, y):
    b, *_ = np.linalg.lstsq(X, y, rcond=None)
    return float(((y - X @ b) ** 2).sum()), np.linalg.matrix_rank(X)


def nested(small, large, y):
    s0, k0 = rss(small, y)
    s1, k1 = rss(large, y)
    d1, d2 = k1 - k0, len(y) - k1
    F = ((s0 - s1) / d1) / (s1 / d2)
    return F, d1, d2, stats.f.sf(F, d1, d2)


def eta(F, d1, d2):
    def solve(target):
        g = lambda z: stats.ncf.cdf(F, d1, d2, z) - target if z > 0 else stats.f.cdf(F, d1, d2) - target
        if g(0) <= 0:
            return 0.0
        top = 1.0
        while g(top) > 0:
            top *= 2
        return optimize.brentq(g, 0, top, xtol=1e-9)
    low, high = solve(0.975), solve(0.025)
    return F * d1 / (F * d1 + d2), low / (low + d2), high / (high + d2)


def cramer(stat, df, size):
    """95% interval of Cramer's V, or nothing when the R analysis reports none."""
    def solve(target):
        g = lambda z: (stats.ncx2.cdf(stat, df, z) if z > 0 else stats.chi2.cdf(stat, df)) - target
        return 0.0 if g(0) <= 0 else optimize.brentq(g, 0, 1e4, xtol=1e-9)
    if stats.chi2.cdf(stat, df) <= 0.025:
        return np.nan, np.nan
    return np.sqrt(solve(0.975) / size), np.sqrt(solve(0.025) / size)


def wilson(x, n):
    z, p = stats.norm.ppf(0.975), x / n
    mid, half = p + z * z / (2 * n), z * np.sqrt(p * (1 - p) / n + z * z / (4 * n * n))
    return (mid - half) / (1 + z * z / n), (mid + half) / (1 + z * z / n)


registry = table("inference/hypothesis_registry.csv").fillna("")
results = table("inference/statistical_inference_results.csv")
results = results[(results.scenario == "available_case") & (results.scope == "primary")]
p_again = {}
for h in registry.itertuples():
    d = full if h.cohort == "full" else under
    keep = [v for v in (h.outcome, h.group_a, h.group_b) if v]
    d = d[keep].dropna()
    if h.levels:
        levels = h.levels.split("|")
        text = d[h.group_a].map(lambda v: str(int(v)) if isinstance(v, (int, float)) else v)
        d = d[text.isin(levels)].assign(**{h.group_a: text[text.isin(levels)]})
    y, a = d[h.outcome], d[h.group_a]
    found = {}
    if h.kind == "welch":
        x1, x2 = (y[a == g].to_numpy(float) for g in levels)
        t = stats.ttest_ind(x1, x2, equal_var=False)
        ci = t.confidence_interval()
        found["first minus second"] = (t.statistic, t.pvalue, x1.mean() - x2.mean(), ci.low, ci.high)
    elif h.kind in ("chi", "proportion"):
        tab = pd.crosstab(a, y)
        plain = stats.chi2_contingency(tab, correction=False)
        used = stats.chi2_contingency(tab, correction=h.kind == "chi")
        if h.kind == "proportion" and len(tab) == 2:
            tab = tab.loc[levels]
            n = tab.sum(axis=1).to_numpy()
            x = tab["Fail"].to_numpy()
            p = x / n
            (l1, u1), (l2, u2) = wilson(x[0], n[0]), wilson(x[1], n[1])
            low = p[0] - p[1] - np.hypot(p[0] - l1, u2 - p[1])
            high = p[0] - p[1] + np.hypot(u1 - p[0], p[1] - l2)
            found["first minus second Fail"] = (used.statistic, used.pvalue, p[0] - p[1], low, high)
        else:
            size = tab.to_numpy().sum() * (min(tab.shape) - 1)
            v = np.sqrt(plain.statistic / size)
            low, high = cramer(plain.statistic, plain.dof, size)
            found["omnibus association"] = (used.statistic, used.pvalue, v, low, high)
    else:
        y = y.to_numpy(float)
        if h.kind == "levene":
            t = stats.levene(*(y[a == g] for g in a.unique()), center="median")
            check("tests", f"{h.id}: statistic by scipy levene", results[results.id == h.id].statistic.iloc[0], t.statistic)
            y = np.abs(y - pd.Series(y).groupby(a.to_numpy()).transform("median").to_numpy())
        one = np.ones((len(y), 1))
        if h.kind in ("levene", "oneway"):
            pairs = {"a": (one, design(dummies(a)))}
        else:
            b = d[h.group_b]
            if h.kind == "binned_factorial":
                a, b = (pd.cut(v, 3) if v.dtype.kind in "if" else v for v in (a, b))
            if h.kind == "continuous":
                A = dummies(a) if a.dtype.kind not in "if" else (a - a.mean()).to_numpy()[:, None]
                B = (b - b.mean()).to_numpy()[:, None]
            else:
                A, B = dummies(a), dummies(b)
            AB = np.column_stack([A[:, [i]] * B[:, [j]] for i in range(A.shape[1]) for j in range(B.shape[1])])
            pairs = {"a": (design(B), design(A, B)), "b": (design(A), design(A, B)), "a:b": (design(A, B), design(A, B, AB))}
        for term, (small, large) in pairs.items():
            F, d1, d2, p = nested(small, large, y)
            found[term] = (F, p, *eta(F, d1, d2))
    for term, values in found.items():
        r = results[(results.id == h.id) & (results.term == term)].iloc[0]
        p_again[(h.id, term)] = values[1]
        for name, value in zip(("statistic", "p_value", "effect", "conf_low", "conf_high"), values):
            if not np.isnan(value):
                check("tests", f"{h.id} {term}: {name}", r[name], value, 1e-5)
p = np.array([p_again[(r.id, r.term)] for r in results.itertuples()])


def holm(p):
    order = np.argsort(p, kind="stable")
    q = np.empty(len(p))
    q[order] = np.minimum(np.maximum.accumulate(p[order] * np.arange(len(p), 0, -1)), 1)
    return q


family = results.family.to_numpy()
for f in np.unique(family):
    for r, q in zip(results[family == f].itertuples(), holm(p[family == f])):
        check("tests", f"{r.id} {r.term}: p adjusted in its family", r.p_holm_family, q, 1e-5)

# Prediction models --------------------------------------------------------------------------------
contract = pd.read_csv(ROOT / "config/phase4_feature_contract.csv")
inputs = contract.variable[contract.retrospective_eligible].tolist()
train, valid, test = (under[split.to_numpy() == s].reset_index(drop=True) for s in ("train", "validation", "test"))


def learn(d):
    rule = {}
    for v in inputs:
        if d[v].dtype.kind in "if":
            rule[v] = float(d[v].median())
        else:
            rule[v] = sorted(d[v].fillna("..MISSING..").unique())
    return rule


def encode(d, rule):
    out = {}
    for v in inputs:
        if isinstance(rule[v], float):
            out[v] = d[v].fillna(rule[v]).to_numpy(float)
            out[v + "__missing"] = d[v].isna().to_numpy(float)
        else:
            s = d[v].fillna("..MISSING..")
            for j, level in enumerate(rule[v][1:], start=2):
                out[f"{v}__L{j}"] = (s == level).to_numpy(float)
    return pd.DataFrame(out)


def ols(X, y):
    inv = np.linalg.inv(X.T @ X)
    b = np.linalg.solve(X.T @ X, X.T @ y)
    e = y - X @ b
    return b, inv, float(e @ e) / (len(y) - X.shape[1])


def logit(X, y):
    centre, spread = X[:, 1:].mean(0), X[:, 1:].std(0)
    Z = design((X[:, 1:] - centre) / spread)
    b = np.zeros(Z.shape[1])
    for _ in range(50):
        m = 1 / (1 + np.exp(-Z @ b))
        step = np.linalg.solve((Z * (m * (1 - m))[:, None]).T @ Z, Z.T @ (y - m))
        b += step
        if np.abs(step).max() < 1e-12:
            break
    slope = b[1:] / spread
    return np.concatenate([[b[0] - slope @ centre], slope])


def risk(X, b):
    return 1 / (1 + np.exp(-X @ b))


rule = learn(train)
Ztrain = encode(train, rule)
varies = [c for c in Ztrain if Ztrain[c].nunique() > 1]
Ztrain = Ztrain[varies]
Zvalid, Ztest = encode(valid, rule)[varies], encode(test, rule)[varies]
y, yv, yt = (d.exam_score.to_numpy(float) for d in (train, valid, test))
f, fv, ft = ((d.pass_status == "Fail").to_numpy(float) for d in (train, valid, test))


def choose_backwards(X, y):
    X = design(X)
    active = list(range(X.shape[1]))
    n, C, c, yy = len(y), X.T @ X, X.T @ y, y @ y
    aic = lambda s: n * np.log((yy - c[s] @ np.linalg.solve(C[np.ix_(s, s)], c[s])) / n) + 2 * len(s)
    now = aic(active)
    while len(active) > 1:
        options = [(aic([a for a in active if a != k]), k) for k in active[1:]]
        best, k = min(options)
        if best >= now - 1e-7:
            break
        now, active = best, [a for a in active if a != k]
    return [a - 1 for a in active[1:]]


chosen = [varies[i] for i in choose_backwards(Ztrain.to_numpy(), y)]
co = table("models/regression_coefficients.csv").set_index("term")
check("linear model", "inputs kept by AIC that differ from the R model", 0, len(set(chosen) ^ (set(co.index) - {"(Intercept)"})))
X, Xv, Xt = (design(Z[chosen].to_numpy()) for Z in (Ztrain, Zvalid, Ztest))
b, inv, s2 = ols(X, y)
e = y - X @ b
h = np.einsum("ij,jk,ik->i", X, inv, X)
hc3 = np.sqrt(np.diag(inv @ ((X * (e / (1 - h))[:, None]).T @ (X * (e / (1 - h))[:, None])) @ inv))
for i, name in enumerate(["(Intercept)"] + chosen):
    check("linear model", f"coefficient {name}", co.estimate[name], b[i])
    check("linear model", f"robust standard error {name}", co.hc3_standard_error[name], hc3[i])


def score_marks(y, p):
    return {"rmse": skm.root_mean_squared_error(y, p), "mae": skm.mean_absolute_error(y, p), "r2": skm.r2_score(y, p)}


def score_risk(y, p):
    hard = p >= 0.5
    tn, fp, fn, tp = skm.confusion_matrix(y, hard).ravel()
    return {
        "accuracy": skm.accuracy_score(y, hard), "balanced_accuracy": skm.balanced_accuracy_score(y, hard),
        "fail_precision": skm.precision_score(y, hard), "fail_recall": skm.recall_score(y, hard),
        "specificity": tn / (tn + fp), "fail_f1": skm.f1_score(y, hard), "roc_auc": skm.roc_auc_score(y, p),
        "pr_auc_average_precision": skm.average_precision_score(y, p), "brier": skm.brier_score_loss(y, p),
        "log_loss": skm.log_loss(y, p), "tp": tp, "fp": fp, "tn": tn, "fn": fn,
    }


tv = table("models/regression_training_validation.csv").set_index(["configuration", "partition"])
for part, yy, XX in (("training", y, X), ("validation", yv, Xv)):
    for name, value in score_marks(yy, XX @ b).items():
        check("linear model", f"{part} {name}", tv.loc[("step_aic", part), name], value)
final = table("models/test_regression.csv").set_index("configuration").loc["selected"]
half = stats.t.ppf(0.975, len(y) - X.shape[1]) * np.sqrt(s2 * (1 + np.einsum("ij,jk,ik->i", Xt, inv, Xt)))
for name, value in score_marks(yt, Xt @ b).items():
    check("linear model", f"test {name}", final[name], value)
check("linear model", "test share inside the 95% range", final.pi_coverage, (np.abs(yt - Xt @ b) <= half).mean())
check("linear model", "test average width of the 95% range", final.pi_mean_width, 2 * half.mean())

diag = table("models/regression_summary.csv").set_index("metric").value
n, k = X.shape
lm = n * skm.r2_score(e**2, X @ np.linalg.lstsq(X, e**2, rcond=None)[0])
check("linear model", "uneven spread: test statistic", diag.heteroscedasticity_LM, lm)
check("linear model", "uneven spread: p", diag.heteroscedasticity_p, stats.chi2.sf(lm, k - 1), 1e-9)
fit = X @ b
unit = (fit - fit.mean()) / fit.std()
check("linear model", "missed curve: F", diag.reset_F, nested(X, np.column_stack([X, unit**2, unit**3]), y)[0], 1e-5)
check("linear model", "largest Cook's distance", diag.max_cook, (e**2 * h / (k * s2 * (1 - h) ** 2)).max())
check("linear model", "adjusted R2", diag.train_adjusted_r2, 1 - (1 - skm.r2_score(y, fit)) * (n - 1) / (n - k))
vif = table("models/regression_vif.csv").set_index("column").vif
for name, value in zip(chosen, np.diag(np.linalg.inv(np.corrcoef(X[:, 1:].T)))):
    check("linear model", f"variance inflation {name}", vif[name], value)

g = logit(design(Ztrain.to_numpy()), f)
gc = table("models/classification_coefficients.csv").set_index("term").estimate
for name, value in zip(["(Intercept)"] + varies, g):
    check("failure model", f"coefficient {name}", gc[name], value, 1e-5)
fold = folds.reindex(train.student_id).to_numpy()
out_of_fold = np.empty(len(f))
for k in range(1, 6):
    inside, outside = train[fold != k], train[fold == k]
    r = learn(inside)
    A = encode(inside, r)
    use = [c for c in A if A[c].nunique() > 1]
    bk = logit(design(A[use].to_numpy()), f[fold != k])
    out_of_fold[fold == k] = risk(design(encode(outside, r)[use].to_numpy()), bk)
odds = lambda p: np.log(p / (1 - p))
platt = logit(design(odds(out_of_fold)), f)
raw_valid = risk(design(Zvalid.to_numpy()), g)
raw_test = risk(design(Ztest.to_numpy()), g)
final_test = risk(design(odds(raw_test)), platt)
tv = table("models/classification_training_validation.csv").set_index(["configuration", "partition"])
for name, value in score_risk(fv, raw_valid).items():
    check("failure model", f"validation {name}", tv.loc[("full", "validation"), name], value)
final = table("models/test_classification.csv").set_index("configuration").loc["selected"]
for name, value in score_risk(ft, final_test).items():
    check("failure model", f"test {name}", final[name], value)
slope = logit(design(odds(final_test)), ft)[1]
check("failure model", "test calibration slope", final.slope, slope, 1e-5)
cv = table("models/cv_classification.csv")
again = np.mean([skm.log_loss(f[fold == k], out_of_fold[fold == k]) for k in range(1, 6)])
check("failure model", "cross-validation log-loss", cv[cv.configuration == "full"].log_loss.mean(), again)

# Model comparison: the new models, on training and validation records only ---------------------------
def whole(columns):
    return np.array([re.sub(r"__(L\d+|missing)$", "", c) for c in columns])


def choose_whole(X, y, names, penalty):
    """Backward selection of whole inputs for the linear model, by fitting every option again."""
    D, n = design(X), len(y)
    C, c, yy, names = D.T @ D, D.T @ y, y @ y, np.concatenate([["1"], names])
    size = lambda keep: n * np.log((yy - c[keep] @ np.linalg.solve(C[np.ix_(keep, keep)], c[keep])) / n) + penalty * keep.sum()
    keep = np.ones(len(names), bool)
    now = size(keep)
    while True:
        options = [(size(keep & (names != v)), v) for v in dict.fromkeys(names[keep]) if v != "1"]
        best, v = min(options)
        if best >= now - 1e-7:
            return set(names[keep]) - {"1"}
        now, keep = best, keep & (names != v)


def loss(kind, y, p):
    return skm.root_mean_squared_error(y, p) if kind == "regression" else skm.log_loss(y, p)


def new_model(kind, d, y, d2, inputs, squares=False):
    r = learn(d)
    A, B = encode(d, r), encode(d2, r)
    use = [c for c in A if A[c].nunique() > 1 and whole([c])[0] in inputs]
    A1, B1 = A[use].to_numpy(), B[use].to_numpy()
    if squares:
        many = [v for v in inputs if isinstance(r[v], float) and d[v].nunique() > 2]
        centre = A[many].mean()
        A1 = np.column_stack([A1, ((A[many] - centre) ** 2).to_numpy()])
        B1 = np.column_stack([B1, ((B[many] - centre) ** 2).to_numpy()])
    if kind == "regression":
        # Standardised columns keep the calculation exact.
        m, s = A1.mean(0), A1.std(0)
        return design((B1 - m) / s) @ np.linalg.lstsq(design((A1 - m) / s), y, rcond=None)[0]
    return risk(design(B1), logit(design(A1), y))


compared = table("comparison/model_comparison.csv").set_index(["kind", "model"])
fold_error = table("comparison/fold_errors.csv").set_index(["kind", "model", "fold"]).error
choice = table("comparison/input_choice.csv")
names = whole(varies)
for rule_name, penalty in (("aic", 2), ("bic", np.log(len(y)))):
    mine = choose_whole(Ztrain.to_numpy(), y, names, penalty)
    theirs = set(choice.input[(choice.kind == "regression") & choice[f"final_{rule_name}"]])
    check("comparison", f"marks: whole inputs by {rule_name} that differ", 0, len(mine ^ theirs))
for kind, target, held in (("regression", y, yv), ("classification", f, fv)):
    for model in ("inputs_aic", "inputs_bic") + (("full_curved",) if kind == "regression" else ()):
        if model == "full_curved":
            chosen_inputs = inputs
        else:
            chosen_inputs = choice.input[(choice.kind == kind) & choice["final_" + model[-3:]]].tolist()
        p_valid = new_model(kind, train, target, valid, chosen_inputs, model == "full_curved")
        check("comparison", f"{kind} {model}: validation error", compared.validation[(kind, model)], loss(kind, held, p_valid))
        if model != "inputs_aic":  # The same inputs were chosen in every fold for the other two.
            for k in range(1, 6):
                a, b2 = fold != k, fold == k
                q = new_model(kind, train[a], target[a], train[b2], chosen_inputs, model == "full_curved")
                check("comparison", f"{kind} {model}: error in fold {k}", fold_error[(kind, model, k)], loss(kind, target[b2], q))
        if kind == "classification":
            s = table("comparison/scores_failure.csv").set_index("model").loc[model]
            alert = p_valid >= 15 / 115
            check("comparison", f"{model}: ROC AUC", s.roc_auc, skm.roc_auc_score(held, p_valid))
            check("comparison", f"{model}: calibration slope", s.slope, logit(design(odds(p_valid)), held)[1], 1e-5)
            cost = 100 * (held * ~alert).sum() + 15 * ((1 - held) * alert).sum()
            check("comparison", f"{model}: cost per 1,000", s.cost_per_1000, 1000 * cost / len(held))

# Principal components -----------------------------------------------------------------------------
pca_sets = pd.read_csv(ROOT / "config/phase7_pca_features.csv")
marks_train, marks_valid = train.exam_score.to_numpy(float), valid.exam_score.to_numpy(float)
fail_train, fail_valid = ((d.pass_status == "Fail").to_numpy(float) for d in (train, valid))


def components(d, names):
    """Middle values, means, spreads and directions, learned from the records in d only."""
    middle = d[names].median()
    x = d[names].fillna(middle)
    centre, spread = x.mean(), x.std()
    values, directions = np.linalg.eigh(np.corrcoef(x.to_numpy().T))
    turn = lambda new: ((new[names].fillna(middle) - centre) / spread).to_numpy()
    return values[::-1], directions[:, ::-1], turn


for name in ("primary_11", "wide_17"):
    names = pca_sets.variable[pca_sets[name]].tolist()
    values, directions, _ = components(train, names)
    shares = np.cumsum(values) / values.sum()
    v = table("pca/variance_explained.csv").query("feature_set == @name").sort_values("component")
    for j, r in enumerate(v.itertuples()):
        check("components", f"{name} PC{j + 1}: eigenvalue", r.eigenvalue, values[j])
        check("components", f"{name} PC{j + 1}: percent up to here", r.cumulative_percent, 100 * shares[j])
    old = table("pca/loadings.csv").query("feature_set == @name")
    old = old.pivot(index="variable", columns="component", values="loading").loc[names].to_numpy()
    for j in range(len(names)):  # The sign of a component means nothing: 1 = same direction.
        check("components", f"{name} PC{j + 1}: same direction", 1, abs(old[:, j] @ directions[:, j]))
    summary = table("pca/comparison_summary.csv").query("feature_set == @name")
    parts = [(train[fold != k], fold != k, train[fold == k], fold == k) for k in range(1, 6)]
    parts = [(*q, components(q[0], names)) for q in parts] + [(train, None, valid, None, components(train, names))]
    for r in summary.itertuples():
        found = []
        for a, ia, b, ib, (values, directions, turn) in parts:
            share = np.cumsum(values) / values.sum()
            count = {"original": len(names), "pca_all": len(names), "pca_2": 2, "pca_5": 5}.get(r.variant)
            if count is None:
                count = int(np.argmax(share >= int(r.variant[-2:]) / 100)) + 1
            if ia is None and r.variant != "original":
                check("components", f"{name} {r.kind} {r.variant}: components", r.components, count)
            D = np.eye(len(names)) if r.variant == "original" else directions[:, :count]
            A, B = design(turn(a) @ D), design(turn(b) @ D)
            goal, held = (marks_train, marks_valid) if r.kind == "regression" else (fail_train, fail_valid)
            learned = goal if ia is None else goal[ia]
            held = held if ia is None else goal[ib]
            if r.kind == "regression":
                guess = B @ np.linalg.lstsq(A, learned, rcond=None)[0]
            else:
                guess = risk(B, logit(A, learned))
            found.append(loss(r.kind, held, guess))
        check("components", f"{name} {r.kind} {r.variant}: mean error over folds", r.cv_mean, np.mean(found[:5]))
        check("components", f"{name} {r.kind} {r.variant}: validation error", r.validation, found[5])

# Bayesian model -----------------------------------------------------------------------------------
# Own sampler (Hamiltonian Monte Carlo written here) instead of Stan. Two samplers never give exactly
# the same numbers, so the limits are parts of the posterior spread (sd): 0.1 sd for a mean, 0.25 sd
# for the ends of an interval and 10% for the sd itself.
def posterior_draws(X, y, scale, seed, chains=16, steps=6, size=0.27, warm=20, keep=400):
    random = np.random.default_rng(seed)
    Z = design(X - X.mean(0))
    precision = 1 / np.concatenate([[10.0], scale]) ** 2
    b = np.zeros(Z.shape[1])
    for _ in range(60):  # Newton steps to the top of the posterior.
        m = risk(Z, b)
        H = (Z * (m * (1 - m))[:, None]).T @ Z + np.diag(precision)
        move = np.linalg.solve(H, Z.T @ (y - m) - precision * b)
        b += move
        if np.abs(move).max() < 1e-10:
            break
    L = np.linalg.cholesky(np.linalg.inv(H))
    W = Z @ L  # Coordinates in which the posterior is nearly a standard normal distribution.

    def height(q, with_value=True):
        B, eta = b[:, None] + L @ q, (Z @ b)[:, None] + W @ q
        grown = np.exp(eta)
        slope = W.T @ (y[:, None] - grown / (1 + grown)) - L.T @ (precision[:, None] * B)
        if not with_value:
            return None, slope
        return y @ eta - np.log1p(grown).sum(0) - (precision[:, None] * B ** 2).sum(0) / 2, slope

    q = random.normal(size=(len(b), chains))
    value, slope = height(q)
    kept, accepted = [], 0
    for turn in range(warm + keep):
        push = random.normal(size=q.shape)
        q2, v2, s2, push2 = q, value, slope, push
        for step in range(steps):
            half = push2 + size / 2 * s2
            q2 = q2 + size * half
            v2, s2 = height(q2, step == steps - 1)
            push2 = half + size / 2 * s2
        gain = (v2 - (push2 ** 2).sum(0) / 2) - (value - (push ** 2).sum(0) / 2)
        yes = np.log(random.uniform(size=chains)) < gain
        q, value, slope = np.where(yes, q2, q), np.where(yes, v2, value), np.where(yes, s2, slope)
        if turn >= warm:
            kept.append(b[:, None] + L @ q)
            accepted += yes.mean() / keep
    B = np.stack(kept)  # turns, coefficients, chains
    between, within = B.mean(0).var(1, ddof=1), B.var(0, ddof=1).mean(1)
    rhat = np.sqrt((keep - 1) / keep + between / within).max()
    B = B.transpose(1, 0, 2).reshape(len(b), -1)
    B[0] -= X.mean(0) @ B[1:]  # Back to the intercept for inputs that are not centred.
    return B, accepted, rhat


drawn = set(table("bayesian/sample_ids.csv").student_id)
sample = train[train.student_id.isin(drawn)]
check("Bayesian model", "sample: records", 10000, len(sample))
sample_fail = (sample.pass_status == "Fail").to_numpy(float)
rule_sample = learn(sample)
wide_sample, wide_valid = encode(sample, rule_sample), encode(valid, rule_sample)
saved = table("bayesian/posterior_summary.csv").set_index(["predictors", "prior", "term"]).sort_index()
prior_table = table("bayesian/prior_scales.csv").set_index(["predictors", "prior", "term"]).scale.sort_index()
score = table("bayesian/metrics.csv").query("evaluation == 'validation'").set_index(["predictors", "model"])
core = ["previous_exam_score", "attendance_percentage", "study_hours_per_day", "practice_tests_completed"]
cases = [(c, p, f2) for c in ("core_4", "full_36") for p, f2 in (("weak", 2.5), ("tight", 0.5), ("wide", 10.0))]


def fit_case(number):
    chosen, prior, factor = cases[number]
    terms = [t for t in saved.loc[(chosen, prior)].index if t != "(Intercept)"]
    X = wide_sample[terms].to_numpy()
    return terms, X, posterior_draws(X, sample_fail, factor / X.std(0, ddof=1), 100 + number)


with ThreadPoolExecutor(3) as pool:
    fits = list(pool.map(fit_case, range(len(cases))))
for (chosen, prior, factor), (terms, X, (B, accepted, rhat)) in zip(cases, fits):
    mine = [c for c in wide_sample if wide_sample[c].nunique() > 1 and (chosen == "full_36" or whole([c])[0] in core)]
    check("Bayesian model", f"{chosen} {prior}: same columns", len(terms), len(set(terms) & set(mine)))
    V = wide_valid[terms].to_numpy()
    scale = factor / X.std(0, ddof=1)
    gap = np.abs(prior_table.loc[(chosen, prior)].loc[terms].to_numpy() / scale - 1).max()
    check("Bayesian model", f"{chosen} {prior}: prior widths", 1, 1 + gap)
    print(f"own sampler, {chosen} {prior}: {accepted:.0%} accepted, largest R-hat {rhat:.4f}")
    if rhat > 1.01:
        sys.exit("The second sampler did not settle; its numbers cannot be used")
    for j, t in enumerate(["(Intercept)"] + terms):
        r = saved.loc[(chosen, prior, t)]
        low, high = np.quantile(B[j], [0.025, 0.975])
        if prior == "weak":
            part = lambda k, x: k * r.sd / abs(x)
            check("Bayesian model", f"{chosen} {t}: mean", r["mean"], B[j].mean(), part(0.1, r["mean"]))
            check("Bayesian model", f"{chosen} {t}: sd", r.sd, B[j].std(ddof=1), 0.1)
            check("Bayesian model", f"{chosen} {t}: low", r.low, low, part(0.25, r.low))
            check("Bayesian model", f"{chosen} {t}: high", r.high, high, part(0.25, r.high))
        else:
            check("Bayesian model", f"{chosen} {prior} {t}: mean", r["mean"], B[j].mean(), 0.1 * r.sd / abs(r["mean"]))
    P = risk(design(V), B)
    s = score.loc[(chosen, f"bayes_{prior}")]
    check("Bayesian model", f"{chosen} {prior}: validation log-loss", s.log_loss, loss("classification", fail_valid, P.mean(1)), 5e-4)
    check("Bayesian model", f"{chosen} {prior}: validation Brier", s.brier, ((P.mean(1) - fail_valid) ** 2).mean(), 5e-4)
    if (chosen, prior) == ("full_36", "weak"):
        U = encode(train[~train.student_id.isin(drawn)], rule_sample)[terms].to_numpy()
        own_risk = {"validation": P.mean(1), "unused_training": risk(design(U), B).mean(1)}
        low, high = np.quantile(P, [0.025, 0.975], axis=1)
        width = table("bayesian/risk_spread.csv").iloc[0]
        limit = 15 / 115
        check("Bayesian model", "risk interval: middle width", width.median_width, np.median(high - low), 0.03)
        check("Bayesian model", "risk interval: share around the limit", width.undecided_share, ((low < limit) & (high >= limit)).mean(), 0.05)

# Alert decisions ----------------------------------------------------------------------------------
# The risks come from the own sampler above, so a few students near a limit may fall on the other
# side. Shares and costs may therefore differ by 1%. The test counts use the published risks and
# must be equal.
own_fail = {"validation": fail_valid, "unused_training": (train[~train.student_id.isin(drawn)].pass_status == "Fail").to_numpy(float)}


def rule_result(p, failed, limit, saves=1.0, support=0.0):
    alert = p >= limit
    found, wrong = (failed * alert).sum(), ((1 - failed) * alert).sum()
    cost = 100 * (failed.sum() - saves * found) + 15 * wrong + support * alert.sum()
    return found, failed.sum() - found, wrong, alert.mean(), found / failed.sum(), 1000 * cost / len(p)


published = table("models/test_predictions.csv")
for r in table("decision/confusion_matrices.csv").itertuples():
    label = f"{r.records} at {r.limit:.3f}"
    if r.records == "test_used_again":
        p, failed, exact = published.failure_probability.to_numpy(), (published.pass_status == "Fail").to_numpy(float), 1e-9
    else:
        p, failed, exact = own_risk[r.records], own_fail[r.records], 0.01
    found, lost, wrong, share, recall, cost = rule_result(p, failed, r.limit)
    check("decisions", f"{label}: students", r.students, len(p))
    check("decisions", f"{label}: failing", r.found + r.missed, failed.sum())
    check("decisions", f"{label}: recall", r.recall, recall, exact)
    check("decisions", f"{label}: alert share", r.alert_share, share, exact)
    check("decisions", f"{label}: precision", r.precision, found / (found + wrong), exact)
    check("decisions", f"{label}: cost", r.cost_per_1000, cost, exact)
every = table("decision/every_limit_validation.csv").set_index("cutoff")
for limit in (0.05, 0.1, 0.12, 0.2, 0.3, 0.7):
    r = every.loc[limit]
    *_, share, recall, cost = rule_result(own_risk["validation"], fail_valid, limit)
    check("decisions", f"limit {limit}: recall", r.recall, recall, 0.01)
    check("decisions", f"limit {limit}: alert share", r.alert_share, share, 0.01)
    check("decisions", f"limit {limit}: cost", r.cost_per_1000, cost, 0.01)
for r in table("decision/support_costs.csv").itertuples():
    label = f"support costs {r.help}, prevents {r.effectiveness}"
    limit = (15 + r.help) / (15 + 100 * r.effectiveness)
    if limit <= 1:
        check("decisions", f"{label}: limit", r.cutoff, limit)
    else:
        check("decisions", f"{label}: nobody alerted", r.alert_share, 0)
        limit = np.inf
    for name, k in (("cost_matching", limit), ("cost_kept", 15 / 115), ("cost_default", 0.5)):
        cost = rule_result(own_risk["validation"], fail_valid, k, r.effectiveness, r.help)[-1]
        check("decisions", f"{label}: {name}", getattr(r, name), cost, 0.01)

# Groups of students -------------------------------------------------------------------------------
# Counts of missed failures and false alerts use the own sampler: up to 3 students (1 in 100 in large
# groups) may fall on the other side of the limit. Differences, intervals and p-values are calculated
# again from the published rates.
def label(d, name):
    if name == "age":
        return np.where(d.age <= 17, "14 to 17", "18 to 20")
    if name in ("internet_access", "private_tuition"):
        return np.where(d[name].astype(int) == 1, "Yes", "No")
    return d[name].fillna("Not recorded").to_numpy(str)


people = {"validation": valid, "unused_training": train[~train.student_id.isin(drawn)]}
rates = pd.read_csv(OUT / "groups/group_rates.csv", keep_default_na=False, na_values=["NA", ""])
members = {}
for r in rates.itertuples():
    inside = label(people[r.records], r.input) == r.group
    p, failed = own_risk[r.records][inside], own_fail[r.records][inside]
    name = f"{r.records} {r.input} {r.group}"
    check("groups", f"{name}: students", r.students, inside.sum())
    enough = failed.sum() >= 100 and (1 - failed).sum() >= 100
    check("groups", f"{name}: large enough", r.enough, enough)
    if not enough:
        continue
    check("groups", f"{name}: failing", r.failing, failed.sum())
    found, lost, wrong, *_ = rule_result(p, failed, 15 / 115)
    for what, reported, again in (
        ("missed", r.missed * r.failing, lost), ("false alerts", r.false_alerts * (r.students - r.failing), wrong)
    ):
        check("groups", f"{name}: {what}", reported, again, max(3 / reported, 0.01))
    check("groups", f"{name}: estimated share", r.estimated_share, p.mean(), 0.01)
    members[(r.records, r.input, r.group)] = r

given = pd.read_csv(OUT / "groups/group_gaps.csv", keep_default_na=False, na_values=["NA", ""])
overall = {k: (rates[(rates.records == k) & (rates.input == "age")]) for k in people}
for r in given[given.measure != "level"].itertuples():
    g, every = members[(r.records, r.input, r.group)], overall[r.records]
    if r.measure == "missed":
        n, all_n = g.failing, every.failing.sum()
        x, all_x = g.missed * n, (every.missed * every.failing).sum()
    else:
        n, all_n = g.students - g.failing, (every.students - every.failing).sum()
        x, all_x = g.false_alerts * n, (every.false_alerts * (every.students - every.failing)).sum()
    x, all_x = round(x), round(all_x)
    p1, p2 = x / n, (all_x - x) / (all_n - n)
    (l1, u1), (l2, u2) = wilson(x, n), wilson(all_x - x, all_n - n)
    name = f"{r.records} {r.input} {r.group} {r.measure}"
    check("groups", f"{name}: difference", r.difference, p1 - p2)
    check("groups", f"{name}: low", r.conf_low, p1 - p2 - np.hypot(p1 - l1, u2 - p2))
    check("groups", f"{name}: high", r.conf_high, p1 - p2 + np.hypot(u1 - p1, p2 - l2))
    q = all_x / all_n
    z = (p1 - p2) / np.sqrt(q * (1 - q) * (1 / n + 1 / (all_n - n)))
    check("groups", f"{name}: p", r.p_value, 2 * stats.norm.sf(abs(z)))
main = given[given.records == "validation"]
for name, value, again in zip(main.input + " " + main.group + " " + main.measure, main.p_holm, holm(main.p_value.to_numpy())):
    check("groups", f"validation {name}: corrected p", value, again)

background = sorted(set(rates.input))
doubtful = [
    "attendance_percentage", "assignment_completion_rate", "practice_tests_completed", "exam_preparation_days",
    "exam_difficulty",
]
wide_train, wide_check = encode(train, rule), encode(valid, rule)
fail_train = (train.pass_status == "Fail").to_numpy(float)
for r in table("groups/fewer_inputs.csv").itertuples():
    out = {"all_inputs": [], "no_background": background, "no_doubtful_timing": doubtful}[r.model]
    keep = [c for c in wide_train if c.split("__")[0] not in out and wide_train[c].nunique() > 1]
    b = logit(design(wide_train[keep].to_numpy()), fail_train)
    p = risk(design(wide_check[keep].to_numpy()), b)
    check("groups", f"{r.model}: log-loss", r.validation, skm.log_loss(fail_valid, p), 1e-5)
    check("groups", f"{r.model}: ROC AUC", r.roc_auc, skm.roc_auc_score(fail_valid, p), 1e-5)
correct = skm.roc_auc_score(fail_valid, -valid.questions_correct)
search = table("groups/leak_search.csv").set_index("input").roc_auc
check("groups", "leak search: correct answers", search["questions_correct"], correct)
check("groups", "leak search: previous mark", search["previous_exam_score"], skm.roc_auc_score(fail_valid, -valid.previous_exam_score))

result = pd.DataFrame(rows, columns=["area", "quantity", "reported", "recalculated", "difference", "tolerance", "agrees"])
(OUT / "review").mkdir(exist_ok=True)
result.to_csv(OUT / "review/independent_check.csv", index=False, lineterminator="\n")
print(result.groupby("area").agrees.agg(["size", "sum"]).rename(columns={"size": "checked", "sum": "agree"}))
if not result.agrees.all():
    print(result[~result.agrees].to_string())
    sys.exit(1)
