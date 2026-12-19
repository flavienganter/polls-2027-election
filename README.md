# A Poll Aggregator for the 2027 French Presidential Election

Interactive version (in French and English): [www.flavienganter.com/presidentielle-2027](https://www.flavienganter.com/presidentielle-2027/).

Estimates of the voting intentions for the first round of the 2027 French Presidential Election (medians of the posterior distributions, and 95%, 90%, 80%, and 50% high density credible intervals) on December 3, 2026 (reference scenario: Marine Le Pen as the RN candidate, Édouard Philippe, Bruno Retailleau, David Lisnard, Dominique de Villepin and Teddy Riner running; see below for Gabriel Attal):

![](https://github.com/flavienganter/polls-2027-election/blob/main/polls_france27_latest.png?raw=true)

Evolutions of voting intentions since February 2026 (medians of the posterior distributions):

![](https://github.com/flavienganter/polls-2027-election/blob/main/polls_france27_evolution.png?raw=true)

## Model

I use data from all voting intention polls fielded since February 26, 2026, based on the survey reports available on the [Commission des sondages website](https://www.commission-des-sondages.fr/notices/). The data (`polls_data_2027.xlsx`) include every first-round scenario tested in each poll, along with its sample size and the exact subsample the published results were computed on. I build on [Heidemanns, Gelman and Morris (2020)](https://hdsr.mitpress.mit.edu/pub/nw1dzd02/release/1) to build a poll aggregator that does just that—aggregating polls—with no prediction intention whatsoever. The model is estimated with Stan.

For each scenario $i$ (part of poll $p\ =\ p_{[i]}$) and each candidate $c$, $s_{ci}^{\*}$ is the (adjusted) share of respondents who indicated support for candidate $c$. $s_{ci}^{\*}$ is typically not available, as polling firm round their estimates, so that one can only observe $s_{ci}$, which tells us that $s_{ci}^{\*}$ lies in an interval $\[b_{ci}^l;b_{ci}^u\]$ around $s_{ci}$ (e.g., $\pm 0.5$ point for results rounded to the unit, $\[0;1\]$ for results published as "< 1%").

Noting $N_i$ the total number of respondents disclosing their voting intentions in the scenario $i$, I model the latent variable $s_{ci}^{\*}$ with a Beta distribution:

$$ s_{ci}^{\*}\ \sim\ \text{Beta}(\theta_{ci}N_i,(1-\theta_{ic})N_i) $$

where $\theta_{ci}$ is defined as

$$ \theta_{ci}\ \equiv\ \text{logit}^{-1}(\psi_c(date_i)\ +\ \mu_{cp\[i\]}\ +\ \lambda_{ch\[i\]}\ +\ U_i\beta_c(date_i)\ +\ H_i\gamma_c) $$

and $date_i$ is the date, centered so that $date_i\ =\ 1$ on the day before candidate $c$'s first poll (February 26, 2026 for most candidates).

I integrate the rounding uncertainty out: the likelihood of the published value $s_{ci}$ is the probability that $s_{ci}^{\*}$ falls in its rounding interval, $\int_{b_{ci}^l}^{b_{ci}^u} f_{\text{Beta}}(s;\theta_{ci}N_i,(1-\theta_{ci})N_i)\,ds$, computed by Gauss-Legendre quadrature (5 points; for results rounded to 0.1 point or less, the density at the published value times the width of the interval).

$N_i$ is the number of respondents on which the published estimates of scenario $i$ are computed (e.g., respondents certain to vote who expressed a voting intention). When polling firms do not disclose it, I approximate it from the information available in the survey report.

Two elements motivate the choice of approximating the posterior distribution by a series of Beta regression models, and not by a single multinomial model, which would arguably be the most logical choice:
1. The Beta distribution allows me to model voting intentions directly instead of indirectly, via the number of respondents who indicated support for a given candidate. This is particularly convenient as the only estimates available, $s_{ci}$, is a rounded and adjusted proportion.
2. Having a series of model, rather than one multinomial model, accommodates very easily the fact that not all polls include all current candidates at every point in time.

### Random Walk

I model the evolutions of voting intentions over time with a random walk. Noting $\alpha_{cw}$ the latent voting intention of candidate $c$ (logit scale, reference scenario) at the start of week $w$,

$$ \alpha_{cw}\ =\ \alpha_{c,w-1}\ +\ \sigma_c z_{cw}, \qquad z_{cw}\ \sim\ \mathcal{N}(0,1), $$

with a half-normal prior $\sigma_c\ \sim\ \mathcal{N}^+(0, 0.1)$ on the weekly volatility, which the data then estimate. $\psi_c(date_i)$ linearly interpolates the weekly values between two consecutive weeks. A poll's date is the median day of the fielding period, or the day immediately following the median when that median is not properly defined. The random walk starts with candidate $c$'s first poll and ends with the most recent poll. Unlike a spline with a few knots, it lets the trend change direction whenever the polls require it, and its uncertainty increases between polls and at the end of the period.

### Poll and House Effects

In order to partially pool information among the various scenarios of the same poll, I include a candidate-specific poll effect $(\mu_{cp\[i\]})$, and I also adjust for house effects $(\lambda_{ch\[i\]})$.

### Scenario Effects

Polls test several scenarios that differ in the set of candidates. $H_i$ is a vector of (centered) dummies describing scenario $i$:
- Gabriel Attal running instead of Édouard Philippe, or in addition to him;
- François Hollande or Olivier Faure running instead of Raphaël Glucksmann;
- François Ruffin running;
- Marine Tondelier or Fabien Roussel not running;
- Bruno Retailleau not running;
- David Lisnard running;
- Dominique de Villepin running;
- Teddy Riner running;
- Marine Le Pen (rather than Jordan Bardella) as the RN candidate.

The effects of David Lisnard's candidacy and of Gabriel Attal's candidacy (instead of or in addition to Édouard Philippe) vary linearly over time, since these candidates' support changed a lot during the period: for these dummies, $\gamma_c$ is the effect on the date of the most recent poll, and the effect changes by $\delta_c$ every 30 days, with a prior $\delta_c\ \sim\ \mathcal{N}(0, 0.5)$. Before the first poll in which the dummy equals 1, the effect is held at its value on that date. The other scenario effects are constant.

Dummies that do not vary across the scenarios in which candidate $c$ is tested are dropped from candidate $c$'s model. The estimates are reported for a reference scenario: Marine Le Pen as the RN candidate, Édouard Philippe, Bruno Retailleau and David Lisnard running (but not Gabriel Attal), Raphaël Glucksmann, Fabien Roussel and Marine Tondelier running, Dominique de Villepin and Teddy Riner (declared candidates) running, and François Ruffin not running. Gabriel Attal's estimates correspond to the scenario in which he runs instead of Édouard Philippe. Jordan Bardella and Marine Le Pen are modeled as a single RN candidate.

Scenarios that include rarely tested candidates (Gérald Darmanin, Sébastien Lecornu, Bruno Le Maire, Ségolène Royal, Jérôme Guedj, Emmanuel Maurel, Sarah Knafo, Christine Lagarde, François Asselineau), that include neither Édouard Philippe nor Gabriel Attal, that do not include Éric Zemmour, or that do not include exactly one of Glucksmann, Hollande and Faure are excluded. Scenarios without Nicolas Dupont-Aignan are kept.

### Other Covariates

The vector $U_i$ includes two (standardized) dummies that adjust for the subsample of respondents that the polling firm calculated their estimates on (all respondents, only respondents who are absolutely sure that they will vote in April 2027, or an intermediary subsample). To allow the effect of these covariates to vary as the election date gets closer, these coefficients incorporate a time trend:

$$ \beta_c^{(u)}(date_i)\ =\ \beta_{c0}^{(u)}\ +\ \nu_c^{(u)}(date_i\ -\ 1). $$
