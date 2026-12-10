# MP04 quiz study guide: SVMs, imputation, and measurement error

Quiz 8, Thursday December 10. It covers Mini-Project 4 and the SVM lecture (Lecture 9, ISL Ch. 9).

## How these quizzes are graded

The question types have repeated all quarter: find the bug in a code snippet, read a table or plot and say what it means or what to do next, rank or circle options, read code and give the numbers, and count how many models get fit.

The rubric gives full credit for the right answer plus the reason. One without the other usually earns half, and naming the wrong problem earns zero even when the writing is good. Your own point losses on earlier quizzes came from four habits, so here are the rules that fix them:

| Habit that cost points | Rule for tomorrow |
|---|---|
| Describing what code does when the question asked for numbers | Underline what the question asks for (a number, a model, a next step) and give it in your first sentence. |
| A vague reason ("same seed") instead of the mechanism | Finish the sentence "this happens because ___" with the lecture's word for it. |
| Reporting a bug that wasn't there | Only report a bug you can point to on a specific line. |
| Extra sentences that turned out to be wrong | If you aren't sure a sentence is true, leave it out. |
| Conclusions that were hedged or implied | Write the conclusion as a full sentence, with the number. |

## The whole project in one paragraph

ELI5: we want to know if people with flexible jobs vote more, but no one in our data was asked both questions. So we teach a computer to guess "flexible job, yes or no" from age, sex, race, and education, using the people who were asked about work. Then we use that guess for the people who were asked about voting. The guesses are wrong about 14% of the time, and wrong guesses make the relationship look weaker than it is, so at the end we scale the estimate back up.

| Step | What you did | What can go wrong |
|---|---|---|
| 1. Clean | Map targets to 0/1, one-hot encode, align columns | Typos in `.map()` give NaN; mismatched columns crash `predict` |
| 2. Scale | MinMax on `df_work`, then transform `df_vote` | Refitting the scaler on `df_vote` changes what each number means |
| 3. Tune | 5FCV over 4 C values and 4 kernels | Picking the max error instead of the min; using accuracy as if it were error |
| 4. Impute | `svm.predict(X_vote_s)` | Predicting on unscaled data |
| 5. Regress | OLS of vote on `work_hat`, age, age², sex | Reading the coefficient as a causal effect, or as "percent" instead of percentage points |
| 6. Correct | Divide β by M(a, b) | Multiplying instead of dividing; using training error for b |

## 1. Data types and one-hot encoding

`prtage` is the only numeric (`int64`) variable. Everything else is stored as text (`object`), so it is categorical.

One-hot encoding turns one categorical column with k categories into k columns of 0s and 1s. `pd.get_dummies()` keeps all k by default (`drop_first=False`).

The two datasets have to end up with the same columns in the same order, because the SVM learns one weight per column position. If `df_vote` has a category that `df_work` doesn't, the fix is to add an all-zero column to the dataset that's missing it. You found this in both directions: citizenship and one race category were missing from `df_vote`, and three race categories were missing from `df_work`.

A subtle consequence: a column that is all zeros in the training data gives the model no information, so a linear SVM puts a weight of zero on it. People in `df_vote` from those three race groups get no race adjustment at all in their prediction.

Why the SVM can keep all k dummies while OLS can't: OLS with an intercept plus a dummy for every category has perfect multicollinearity (the dummies always add up to 1, the same as the intercept column), so the coefficients aren't identified. That is the dummy variable trap. The SVM solves an optimization problem with the constraint Σβⱼ² = 1 and doesn't invert X'X, so the extra column causes no error. In your regression you used one `male` dummy, which avoids the trap.

## 2. Scaling

MinMax scaling: x_scaled = (x − min) / (max − min), where min and max come from the training data only.

Worked example with different numbers. Suppose training ages run from 20 to 80. A 62-year-old becomes (62 − 20) / 60 = 0.70. If a person in the new data is 85, they become (85 − 20) / 60 = 1.08. That is fine: transformed test values can fall outside [0, 1], and that is not a bug.

Why scale before an SVM: the SVM chooses the hyperplane from distances between observations (the margin, and the inner products or distances inside the kernel). The constraint Σβⱼ² = 1 treats every predictor's coefficient the same, so a predictor measured in big units, like age in years, would dominate the distance while the 0/1 dummies barely count. Scaling puts everything on the same range so each predictor can matter.

Why fit the scaler on `df_work` only and `transform` `df_vote`: the model learned "0.5 means age 50." If you refit the scaler on `df_vote`, 0.5 would mean a different age, and the model would be reading the wrong numbers.

## 3. SVM concepts from lecture

ELI5: draw a line (or a flat sheet, in more dimensions) that puts flexible workers on one side and non-flexible on the other, and make the empty strip around the line as wide as you can. That strip is the margin.

A hyperplane in p dimensions is β₀ + β₁X₁ + ... + βₚXₚ = 0. It's a line when p = 2 and a plane when p = 3. You classify a point by the sign of f(x): positive is one class, negative is the other.

| Model | What it does | Problem it fixes |
|---|---|---|
| Maximal margin classifier | Widest margin with no point allowed on the wrong side | (Needs perfectly separable data) |
| Support vector classifier (soft margin) | Lets some points violate the margin or hyperplane, controlled by C | Non-separable data, noisy data, tiny margins |
| Support vector machine | SVC with a kernel, which gives non-linear boundaries | Data where no straight boundary works |

### Slack variables εᵢ

| Where observation i sits | εᵢ |
|---|---|
| Correct side of the margin | εᵢ = 0 |
| Wrong side of the margin, correct side of the hyperplane | 0 < εᵢ ≤ 1 |
| Wrong side of the hyperplane (misclassified) | εᵢ > 1 |

Support vectors are the observations on the margin or on the wrong side of it. Only they affect the boundary, which is why the SVM is robust to points far from the hyperplane.

### The C trap: ISL and sklearn use C in opposite directions

This is the most likely trick question.

| | ISL's C (a "budget" for violations) | sklearn's `C` (a "cost" per violation) |
|---|---|---|
| No violations allowed | C = 0 | C → ∞ |
| Bigger C means | More violations allowed, wider margin | Fewer violations allowed, narrower margin |
| More support vectors when C is | Larger | Smaller |
| Bias and variance as C grows | More bias, less variance | Less bias, more variance |
| More regularization means | Larger C | Smaller C |

In your notebook you used sklearn, so "C = 5 and C = 10 tie, I keep the smaller C because it is more regularized" is the sklearn direction.

### Kernels

A kernel K(xᵢ, xᵢ') measures how similar two observations are. The boundary becomes f(x) = β₀ + Σ αᵢ K(x, xᵢ), summing only over the support vectors (αᵢ is zero for every other point). That is the kernel trick: you get a non-linear boundary without building all the polynomial terms, and you only estimate parameters for the support vectors.

| Kernel | Formula | Shape |
|---|---|---|
| Linear | Σⱼ xᵢⱼ xᵢ'ⱼ (the dot product) | Straight boundary; this is just the SVC |
| Polynomial | (1 + Σⱼ xᵢⱼ xᵢ'ⱼ)ᵈ | Curved; sklearn's default degree is 3 |
| Radial (rbf) | exp(−γ Σⱼ (xᵢⱼ − xᵢ'ⱼ)²) | Very local; larger γ gives a wigglier boundary and more variance |

Worked example with x = (1, 0) and x' = (0.5, 1): the dot product is 1(0.5) + 0(1) = 0.5. The polynomial kernel with d = 2 is (1 + 0.5)² = 2.25. The squared distance is 0.5² + 1² = 1.25, so the radial kernel with γ = 1 is e^(−1.25) ≈ 0.29.

### More than two classes

| Method | Number of SVMs for K classes | How it classifies |
|---|---|---|
| One vs. all (OVA) | K | Class with the largest f̂ₖ(x) |
| One vs. one (OVO) | K(K − 1)/2 | Class that wins the most pairwise votes |

With K = 4: OVA fits 4, OVO fits 6.

### SVM or logistic regression?

From the lecture: when classes are nearly separable, SVM and LDA beat logit. When they aren't, logit and SVM perform about the same. If you need probabilities, use logit, because an SVM gives a class and a distance, not a probability. For non-linear boundaries, SVMs are popular. Let cross-validation decide.

## 4. Cross-validation and choosing the model

Counting fits: 4 values of C × 4 kernels = 16 models, and each one is fit 5 times in 5FCV, so the grid search fits 80 SVMs. Refitting the winner on all of `df_work` adds 1, for 81.

`cross_val_score(..., scoring="accuracy")` returns 5 accuracies, one per fold. The CV error rate is 1 − (mean of those accuracies). Pick the combination with the lowest error, which is `idxmin` on error or `idxmax` on accuracy.

Training accuracy vs. CV accuracy: training accuracy (your 0.866) is measured on data the model already saw, so it's optimistic. The CV accuracy (0.862) is measured on held-out folds, so it estimates performance on new people. A small gap between them means little overfitting.

Naive baseline: the dumbest classifier predicts the majority class for everyone. In `df_work`, 60.6% are flexible, so predicting "flexible" for everyone has an error rate of 1 − 0.606 = 0.394. The SVM's 0.138 is far better than that, which is the comparison a grader wants when you say an error rate is "good."

How to read your CV table:

| kernel | C = 0.1 | C = 1 | C = 5 | C = 10 |
|---|---|---|---|---|
| linear | 0.1390 | 0.1390 | 0.1384 | 0.1384 |
| poly | 0.1554 | 0.1470 | 0.1474 | 0.1492 |
| rbf | 0.1606 | 0.1454 | 0.1472 | 0.1486 |
| sigmoid | 0.2034 | 0.3394 | 0.3330 | 0.3346 |

The linear kernel wins at every C, so the extra flexibility of poly and rbf didn't lower out-of-sample error. For rbf, C = 0.1 is too regularized (underfits), C = 1 is best, and error creeps up again at 5 and 10 as the boundary starts fitting noise. That U-shape is the bias-variance trade-off.

## 5. Imputation

You trained on one sample and predicted on another. That only works under two assumptions:

1. The relationship between demographics and flexible work is the same in both samples. The CPS supplements go to random subsets of the same survey, which makes this plausible.
2. The SVM's error rate in `df_vote` is about the same as its CV error in `df_work`. That is why b in M(a, b) comes from CV.

Summary statistics of a 0/1 variable: the mean is the share of 1s; the median is 1 if more than half are 1s; and the standard deviation is about √(p(1 − p)). With p = 0.3, sd ≈ 0.46.

The imputed share can differ from the share in the training data when the two samples have different demographics. Your `df_vote` sample is older on average than `df_work`.

## 6. The OLS regression

With a 0/1 outcome, OLS is a linear probability model. Each coefficient is a change in the probability of voting, so you interpret it in percentage points. A coefficient of 0.15 means "15 percentage points more likely to vote," which is different from "15% more likely."

Quadratic in age: with vote = ... + β₁·age + β₂·age², the effect of one more year is β₁ + 2β₂·age, and the curve turns at age* = −β₁ / (2β₂). Example with different numbers: β₁ = −0.03 and β₂ = 0.0003 give age* = 0.03 / 0.0006 = 50. If the turning point is outside the ages in your data, the relationship moves in one direction over the whole sample.

Points the discussion should make:

- It's an association, not a causal effect. People with flexible jobs differ in other ways (income, occupation) that also affect voting.
- `work_hat` is built only from demographics, so it can't carry any information about work that isn't already in age, sex, race, citizenship, and education. The coefficient partly reflects whichever of those the SVM leans on most. You can check which by looking at `svm.coef_` (available for the linear kernel only).
- `work_hat` is wrong for about 14% of people, which biases the coefficient toward zero. That leads into Q8 and Q9.

## 7. Measurement error and M(a, b)

ELI5: if some people labeled "flexible" are actually not flexible, and the reverse, the two groups you are comparing are partly mixed together. Mixed groups look more alike than the true groups, so the difference between them shrinks. That shrinking is attenuation bias.

M(a, b) = [1 / (1 − 2b)] × [1 − (1 − b)b / a − (1 − b)b / (1 − a)]

| Symbol | Meaning | Where it comes from |
|---|---|---|
| a | Share of imputed values that are flexible | Mean of `work_hat` in `df_vote` |
| b | Misclassification rate | CV error from Q3 |

Corrected estimate = β̂ / M. Because M is below 1 whenever 0 < b < 0.5, dividing makes the estimate larger in magnitude. It's divided because the estimate you observe is the true effect times M.

How M behaves:

- If b = 0 (no errors), M = 1 and nothing changes.
- When a = 0.5, the formula simplifies to M = 1 − 2b. So b = 0.2 gives M = 0.6, and b = 0.25 gives M = 0.5.
- As b grows, M falls and the correction gets bigger. If b gets too large compared to a or 1 − a, M can go to zero or negative and the correction breaks down.

Worked example with different numbers: a = 0.4, b = 0.1. Then (1 − b)b = 0.09. 0.09 / 0.4 = 0.225 and 0.09 / 0.6 = 0.15, so the bracket is 1 − 0.225 − 0.15 = 0.625. The first factor is 1 / 0.8 = 1.25. M = 1.25 × 0.625 = 0.781. If β̂ = 0.20, the corrected estimate is 0.20 / 0.781 = 0.256.

Why b should be the CV error and not the training error: training error is too optimistic, so b would be too small, M would be too close to 1, and you'd under-correct.

## 8. Your MP04 numbers (for reference only)

| Quantity | Value |
|---|---|
| Best model | linear kernel, C = 5 (tied with C = 10) |
| 5FCV error | 0.1384 |
| Training accuracy | 0.866 |
| Imputed share flexible (a) | 0.549 (2,747 of 5,000) |
| Actual share flexible in `df_work` | 0.606 |
| β̂ on `work_hat` | 0.321 (robust SE 0.022) |
| M(a, b) | 0.717 |
| Corrected β | 0.448 |

## 9. Bug hunt

Each snippet has exactly one bug. Find the line, say what it breaks, and give the fix. Answers are in the practice quiz below.

```python
# Snippet A
scaler = MinMaxScaler()
X_train_s = scaler.fit_transform(X_train)
X_new_s = scaler.fit_transform(X_new)
```

```python
# Snippet B
train = pd.get_dummies(df_train, columns=CAT_VARS, dtype=int)
new = pd.get_dummies(df_new, columns=CAT_VARS, dtype=int)
model.fit(train.drop(columns="y"), train["y"])
new["y_hat"] = model.predict(new)
```

```python
# Snippet C
results["cv_acc"] = [cross_val_score(SVC(kernel=k, C=c), X, y, cv=kf).mean()
                     for k, c in grid]
best = results.loc[results["cv_acc"].idxmin()]
```

```python
# Snippet D
b = 1 - accuracy_score(y_train, svm.predict(X_train_s))
```

```python
# Snippet E
beta_corrected = ols.params["x_hat"] * M(a, b)
```

```python
# Snippet F
df["voted"] = df["voted"].map({"Voted": 1, "Did Not Vote": 0})
# the raw values are "voted" and "did not vote"
```

## 10. Practice quiz

Try each question on paper before opening the answer.

**1.** You are using sklearn's `SVC`. You raise `C` from 1 to 100. What happens to the width of the margin, the number of support vectors, and the variance of the classifier?

<details><summary>Answer</summary>

The margin gets narrower, there are fewer support vectors, and variance goes up. In sklearn, C is the cost of each violation, so a larger C allows fewer violations. In ISL's notation the direction is the reverse.
</details>

**2.** An observation has εᵢ = 0.4. Where is it, and is it a support vector?

<details><summary>Answer</summary>

It is on the wrong side of the margin but on the correct side of the hyperplane, so it is classified correctly. It is a support vector, because any observation on or past the margin is one.
</details>

**3.** A grid search tries 3 kernels and 5 values of C with 10-fold CV, then refits the best model on the full data. How many SVMs are fit?

<details><summary>Answer</summary>

3 × 5 = 15 models, each fit 10 times, gives 150. The refit adds 1, for 151.
</details>

**4.** Training ages range from 25 to 75. What is the scaled value of a 40-year-old? Of an 80-year-old in the new data? Is the second one a problem?

<details><summary>Answer</summary>

(40 − 25) / 50 = 0.30. (80 − 25) / 50 = 1.10. It isn't a problem: the scaler uses the training min and max, so new data can fall outside [0, 1].
</details>

**5.** Why must you scale the predictors before fitting an SVM, but not before fitting a decision tree?

<details><summary>Answer</summary>

The SVM uses distances between observations and the constraint Σβⱼ² = 1, so a predictor with a large range would dominate the margin. A tree splits one variable at a time at a threshold, and rescaling a variable doesn't change which observations fall on each side of a split.
</details>

**6.** For x = (2, 1) and x' = (1, 1), compute the linear kernel, the polynomial kernel with d = 2, and the radial kernel with γ = 0.5.

<details><summary>Answer</summary>

Linear: 2(1) + 1(1) = 3. Polynomial: (1 + 3)² = 16. The squared distance is (2 − 1)² + (1 − 1)² = 1, so radial: e^(−0.5) ≈ 0.61.
</details>

**7.** A classifier has 5 classes. How many binary SVMs do one-vs-all and one-vs-one fit?

<details><summary>Answer</summary>

One-vs-all fits 5. One-vs-one fits 5 × 4 / 2 = 10.
</details>

**8.** In a training sample, 70% of people have the outcome. A classifier has a CV error of 0.25. Is that good?

<details><summary>Answer</summary>

Only somewhat. Predicting the majority class for everyone gives an error of 1 − 0.70 = 0.30, so the classifier improves on the naive baseline by only 5 percentage points.
</details>

**9.** OLS of voting (0/1) on a flexible-work dummy gives a coefficient of 0.12 with p < 0.01. Write the interpretation in one sentence.

<details><summary>Answer</summary>

Holding the other controls fixed, people with flexible work are 12 percentage points more likely to vote, and the association is statistically significant at the 1% level. (It's an association, not a causal effect.)
</details>

**10.** The age coefficients are β₁ = −0.04 and β₂ = 0.0005. At what age does the effect of age on voting change sign?

<details><summary>Answer</summary>

age* = 0.04 / (2 × 0.0005) = 0.04 / 0.001 = 40. Below 40 the probability of voting falls with age; above 40 it rises.
</details>

**11.** Compute M(a, b) for a = 0.5 and b = 0.15. If β̂ = 0.21, what is the corrected estimate? Is it larger or smaller, and why?

<details><summary>Answer</summary>

With a = 0.5, M = 1 − 2b = 1 − 0.30 = 0.70. The corrected estimate is 0.21 / 0.70 = 0.30. It's larger, because misclassification in a binary regressor biases the OLS coefficient toward zero (attenuation bias), and dividing by M < 1 undoes that.
</details>

**12.** A classmate sets b equal to the training error instead of the CV error. Which way does that push the corrected estimate?

<details><summary>Answer</summary>

Training error is lower than the true error rate, so b is too small, M is too close to 1, and the corrected estimate is too small (closer to the uncorrected one). It under-corrects.
</details>

**13.** In sklearn, C = 5 and C = 10 give the same CV error for the linear kernel. Which do you pick and why?

<details><summary>Answer</summary>

C = 5. In sklearn, a smaller C means more regularization (a wider margin and lower variance), so with equal CV error you choose the simpler model.
</details>

**14.** Can you put dummies for every category plus an intercept into the SVM? Into OLS?

<details><summary>Answer</summary>

Into the SVM, yes, since it doesn't invert X'X. Into OLS, no: the dummies always sum to 1, the same as the intercept, so the design matrix has perfect multicollinearity (the dummy variable trap). Drop one category in OLS.
</details>

**15.** When should you pick logistic regression over an SVM?

<details><summary>Answer</summary>

When you need predicted probabilities, since an SVM gives classes, not probabilities. When the classes aren't close to separable, the two perform about the same, so cross-validation should decide.
</details>

**16.** Bug hunt answers.

<details><summary>Answer</summary>

A: The third line refits the scaler on `X_new`, so the same raw value maps to a different scaled value than in training. Use `scaler.transform(X_new)`.

B: The two datasets were encoded separately and never aligned, so their columns differ and `predict` raises a feature mismatch error. Reindex both to the same column list, with `fill_value=0`. (`new` also has no `y` column to drop, but the column mismatch is what breaks it.)

C: `cv_acc` holds accuracy, so `idxmin` picks the worst model. Use `idxmax` on accuracy, or compute error as 1 − accuracy and use `idxmin`.

D: That's the training error, which is too optimistic for b. Use the CV error from the grid search.

E: The correction multiplies by M instead of dividing, which shrinks the estimate further toward zero. Use `ols.params["x_hat"] / M(a, b)`.

F: The keys don't match the raw strings ("Voted" vs. "voted"), so every value maps to NaN. Use the exact strings, and check with an assert that nothing is missing.
</details>

## Last check before you walk in

- sklearn C and ISL C point in opposite directions.
- Support vectors are the points on or past the margin, and only they set the boundary.
- Fit the scaler on the training data, then only transform new data.
- Error is 1 − accuracy. Pick the minimum error, and compare it with the naive baseline.
- A 0/1 outcome means the coefficient is in percentage points.
- Misclassification pulls β toward zero. Divide by M to correct it, and use the CV error for b.
- Lead every answer with the thing that was asked, followed by "because" and the mechanism.
