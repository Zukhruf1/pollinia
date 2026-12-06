## Methods

### Data
Twenty-four quantitative plant–pollinator (flower-visitation) networks distributed with the
R package `bipartite` (Dormann et al. 2008), originally published by Vázquez & Simberloff (2002, 2003),
Barrett & Helenurm (1987), Bezerra et al. (2009), Elberling & Olesen (1999), Inouye & Pyke (1988),
Junker et al. (2013), Kato et al. (1990), Kevan (1970), Memmott (1999), Mosquin & Martin (1967),
Motten (1986), Olesen et al. (2002), Olito & Fox (2015), Ollerton et al. (2003), Schemske et al. (1978)
and Small (1976). Cell values are visit (or individual) counts. Species names are only cosmetically
cleaned; no records are merged or dropped. Visitors include bees, flies, beetles, butterflies, wasps,
birds and one gecko, so the networks are *plant–pollinator* (flower-visitor) networks, not bee-only.

### Network structure
Per network: connectance; NODF nestedness (Almeida-Neto et al. 2008) with a z-score against 100
curveball null matrices that keep every species' degree (Strona et al. 2014); weighted NODF;
H2′ specialisation (Blüthgen et al. 2006), which is already standardised against its own null
expectation; and bipartite modularity Q from Beckett's (2016) LPAwb+ algorithm (best of 3 runs),
with a z-score against 30 `vaznull` matrices that keep connectance (Vázquez et al. 2007).

### Link prediction
*Candidates.* All observed links plus up to three times as many unobserved pairs, sampled within the
same network. Negatives never pair species from different studies.

*Features (16).* Computed on the network with the target link removed: degree, visit total and
betweenness of both partners (as within-network percentiles), the degree product (preferential
attachment), Blüthgen's d′ of both partners, the number of 3-paths connecting the pair (the bipartite
analogue of common neighbours) and its degree-normalised form, the rank-3 SVD reconstruction score and
the distance between the partners on the second latent axis (latent-trait matching; Rohr et al. 2010),
co-membership of the same LPAwb+ module, and network size and shape.

*Leakage control.* Outer 5-fold CV stratified by network × class. Test-fold features are computed
after deleting every test link. Training-row features use an inner 5-fold edge drop-out, so each
training pair is also described by a network that does not contain its own link. A unit test verifies
that deleting a held-out link before or after feature construction gives identical features, and a
deliberately leaky builder fails the same test.

*Models.* Random forest (`ranger`, 500 trees, mtry tuned by out-of-bag Brier score), elastic-net
logistic regression (`glmnet`, α ∈ {0.1, 0.5, 0.9}, λ by inner CV) and an RBF-kernel SVM (`e1071`,
cost × γ grid tuned on a held-out part of the training fold). All tuning happens inside the training
fold. Three untrained heuristics (degree product, 3-path count, SVD score) are reported as baselines,
and a random forest trained on labels permuted within each network is the negative control.

*Metrics.* ROC-AUC and average precision per outer fold (mean ± SD), Brier score for probabilistic
models, pooled out-of-fold ROC and precision–recall curves, calibration, per-network AUC and paired
DeLong tests.

*Learning curve.* Random forest retrained on 10 %, 20 %, …, 100 % of the labelled training pairs
(stratified by network × class), 5 repetitions × 5 outer folds per fraction, always scored on the
untouched test fold.

### Co-extinction
`bipartite::second.extinct` removes pollinators either at random (100 replicates) or in a fixed
most-connected-first order (ties broken by visit totals); a plant goes extinct when it has no
remaining partner. Robustness R is the area under the attack curve (Burgos et al. 2007).

### Trait-matching positive control
The field networks lack species-level morphology, so morphological trait-matching features are
evaluated on simulated networks with the same dimensions and link counts. Links are drawn with
probability ∝ exp(−2·max(0, log(tube/tongue)) − 1.5·|log(body/corolla)| + 0.5·log abundances).
Two controls carry no trait-matching signal: species traits drawn independently of the links (fixed per
species, so a model can still use them as species identifiers) and noise drawn independently for every
pair.

### Reproducibility
`Rscript run_all.R` rebuilds every table, figure and the app data from the package data.
`Rscript tests/run_tests.R` runs the test suite. Seeds are fixed throughout.
