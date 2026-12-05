# HW5 Part A completed text (Introduction, Methods 1–2, Results 1)

Run completed on 5 December 2026 using R 4.6.1 and NbClust 3.0.1. The original filename is retained for the group handoff.

Numbers in the Introduction come from `output/table_01_variable_summary.csv`
(`code/HW5_prepare_data.R`). Results 1 is completed from `output/table_02_nbclust_votes.csv`,
`output/fig_01_scree_plot.png`, `output/fig_02_nbclust_votes.png` and
`output/analysis_handoff_summary_nbclust.txt` (`code/HW5_nbclust_analysis.R`).
The scree calculation and planned Part C use `code/HW5_parameters.R`: seed 671, nstart = 25, iter.max = 100. NbClust uses its package-internal defaults, described below. The selected `HW5_K` is 2.

## Introduction (drop-in text)

This report groups Philadelphia's 1,720 Census block groups into neighborhood types using
k-means cluster analysis. The data are the block-group file used in Homeworks 1 and 2, with
five Census variables supplied for the course: median house value (MEDHVAL), median household income
(MEDHHINC), the percentage of individuals with at least a bachelor's degree (PCTBACHMOR), the
percentage of housing units that are single-family detached houses (PCTSINGLES), and the
percentage of housing units that are vacant (PCTVACANT). The file has no missing values.
Block groups differ widely: the mean of block-group median house values is $66,288 and the mean
of block-group median household incomes is $31,542. The block-group means for bachelor's degree
attainment, detached housing and vacancy are 16.1%, 9.2% and 11.3%, respectively. These are
unweighted averages across block groups, not population-weighted citywide rates. Recorded
percentages are zero in 143 block groups for bachelor's attainment, 306 for detached housing
and 163 for vacancy. One block group records a median house value of $1,000,001 and two record
median household incomes of $200,001. These extreme coded values were retained without
trimming or transformation.

Homeworks 1 and 2 examined each variable on its own or as a predictor of house value. K-means
clustering looks at all five variables together and sorts block groups into a small number of
groups whose members resemble each other more than they resemble members of other groups. This
helps answer several questions. How many distinct kinds of neighborhoods does Philadelphia have
along these dimensions? Which combinations of housing value, income, education, housing type and
vacancy define each kind? Do block groups of the same kind sit next to each other on the map? The
report first chooses the number of clusters with a scree plot and the NbClust diagnostics, then
describes the resulting clusters and maps them.

## Methods 1. How the k-means algorithm works (drop-in text)

K-means divides observations into a number of clusters, k, chosen in advance. Each cluster is
summarized by its centre, the mean of every variable among its members. Before clustering, each
variable is standardized with R's `scale` command: its mean is subtracted and the result is
divided by its standard deviation. Without this step, the dollar variables, which vary by tens of
thousands, would outweigh the percentage variables in every distance calculation.

The algorithm then proceeds in steps:

1. Choose k starting centres. R picks k observations at random to serve as the first centres.
2. Assign every block group to the nearest centre, measured by Euclidean distance across the five
   standardized variables.
3. Recalculate each centre as the mean of the block groups now assigned to it.
4. Repeat steps 2 and 3 until no block group changes cluster, or until the maximum number of
   iterations (100 here) is reached.

Each step lowers, or leaves unchanged, the within-cluster sum of squares: the total squared
distance from every block group to its cluster centre. The final solution is a local minimum of
this quantity, which depends on the starting centres. We therefore set `nstart = 25`: R runs the
algorithm from 25 different random sets of starting centres and keeps the solution with the
smallest within-cluster sum of squares. The random seed is fixed at 671 so that the results can be
reproduced. R's default Hartigan-Wong algorithm is used; it follows the same logic but moves a
point only when the move lowers the total within-cluster sum of squares.

Because k must be chosen beforehand, we compare solutions with 1 to 20 clusters on a scree plot of
the within-cluster sum of squares. The point where adding a cluster stops reducing it sharply, the
elbow, suggests a reasonable k. We also run the NbClust package, which computes 26 indices of
cluster quality for k = 2 to 15. The numerical indices propose their preferred k. We choose the k proposed
by the largest number of indices; if two values tie, we take the smaller one. Two of the indices,
Hubert and D index, are graphical and are read from their plots rather than counted as votes.

The 25-start and 100-iteration settings above apply to our direct `kmeans` calls for the scree
plot and the planned final fit in Part C. NbClust 3.0.1 does not pass these settings through:
its internal k-means calls reset the seed to 1 and use the R defaults of one start and ten
iterations. We retained the package's standard implementation. Thus its numerical criteria
and the scree plot need not evaluate identical fitted partitions at each k. No convergence
warnings were reported in this run.

## Methods 2. Limitations of k-means (drop-in text)

- **k must be set in advance.** The algorithm cannot say how many groups exist. The scree plot and
  NbClust help, but different diagnostics often favor different values.
- **The result depends on the starting centres.** Different random starts can lead to different
  local minima. Multiple starts (`nstart = 25`) reduce, but do not remove, this dependence;
  a fixed seed makes the chosen run reproducible.
- **Clusters are assumed to be compact and roughly round.** Because it minimizes squared distances
  to a mean, k-means favors spherical clusters of similar spread. It handles elongated or irregular
  groups poorly, and it tends to split a large group rather than leave clusters very unequal.
- **Results depend on scaling.** Standardizing gives each variable equal weight, which is itself a
  choice. Variables that are strongly correlated, such as house value, income and education,
  effectively count more than once.
- **Extreme values pull the centres.** Means are sensitive to outliers. The extreme coded house
  value and income observations can shift a centre or form a very small cluster of their own.
- **Numeric inputs.** Standard k-means uses numeric variables; unordered categories cannot
  be included directly as arbitrary numeric codes.
- **Space is ignored.** Location plays no part in the algorithm, so block groups in one cluster need
  not be next to each other. Whether they are is a separate question, examined with the map in
  Results 4.
- **Every observation is assigned.** K-means has no notion of noise, so an unusual block group is
  forced into the nearest cluster.

## Results 1. Scree plot and NbClust

Figure 1 (`fig_01_scree_plot.png`) shows within-cluster sum of squares (WSS) for k = 1–20.
The one-cluster value is 8,595, equal to (1,720 - 1) x 5 for five standardized variables.
WSS falls to 5,963.78 at k = 2 (a 30.6% reduction), 4,742.09 at k = 3 (20.5% from the
previous solution), and 3,820.51 at k = 4 (19.4%). It declines further to 3,356.38 at k = 5
and 2,902.44 at k = 6. Beyond about six clusters, the curve is noticeably flatter, although
WSS continues to decrease. The plot suggests a broad bend around k = 4–6 rather than a
single unambiguous elbow; it does not uniquely select k = 2.

Table 2 (`table_02_nbclust_votes.csv`) lists the preferred number of clusters for each
NbClust diagnostic. Of the 26 indices requested, 24 returned valid numerical choices and
two were graphical. Figure 2 (`fig_02_nbclust_votes.png`) summarizes the 24 votes:

| Number of clusters | Votes |
|---:|---:|
| 2 | 8 |
| 3 | 3 |
| 4 | 3 |
| 7 | 2 |
| 8 | 1 |
| 9 | 1 |
| 15 | 6 |
| **Total** | **24** |

The Hubert plot (`fig_03_nbclust_graphical_1.png`) has its largest plotted second-difference
peak at k = 5; the D index plot (`fig_03_nbclust_graphical_2.png`) has its largest plotted
second-difference peak at k = 3. These graphical suggestions are reported separately and
are not added to the numerical votes. They reinforce that the diagnostics do not all
support the same level of detail.

### Results 1(a). Selected number of clusters

Following the assignment's rule of choosing the number preferred by the largest number of
diagnostics, we select **k = 2**. It receives 8 of 24 votes (33.3%), more than any other
candidate; there is no tie. This is a plurality of the votes, not a majority exceeding 50%.
The runner-up, k = 15, receives six votes and lies at the upper limit of the tested range.
The vote distribution and the gradual scree curve therefore support interpreting k = 2 as
the assignment's selected, relatively coarse grouping rather than an undisputed true number
of neighborhood types. We retain the specified search range and selection rule.

`HW5_K <- 2` has been written into `code/HW5_parameters.R`. Part C should use the saved
standardized data and this value in its final k-means fit with seed 671, nstart = 25 and
iter.max = 100, then evaluate the cluster means and descriptive names. The final fit should
be generated by Part C rather than copied from NbClust's internal `Best.partition`.

## Implementation reference

The distinction between the direct k-means settings and NbClust's internal settings was
checked in the installed NbClust 3.0.1 function. Package reference:
[NbClust documentation](https://search.r-project.org/CRAN/refmans/NbClust/html/NbClust.html).
The original analytical scope and assignment selection rule were retained.
