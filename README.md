
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Dynamic Zoning

A team of drones has to visit the most valuable points in an area before
their batteries run out, and the value of a point can change while they
are in the air. This R package splits the area into one zone per drone,
plans a route in each zone, and updates the routes as the drones learn
more. It was made as a final-semester project in Mathematics-Economics
at Aalborg University in 2022.

Operations researchers know the problem as the *team orienteering
problem*, here with uncertain profits.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("Rosenkrands/dz")
```

The repository also holds the results of the experiment, so the download
is large.

## How it works

The package includes seven test instances from the literature. This one
has 101 points, and every drone starts and ends at the red triangle.
Larger points are worth more.

``` r
library(dz)
set.seed(1)

inst <- test_instances$p7_chao
info <- generate_information(inst, r = 20)
p_inst <- prepare_instance(inst, generate_variances(inst), info)
plot(inst)
```

<img src="man/figures/README-instance-1.png" width="70%" />

**1. Find the zones.** The package builds many good routes for a single
drone, groups the routes that resemble each other, and turns each group
into a zone.

``` r
L <- 100 # the range of each drone
k <- 4   # the number of drones

clust <- rb_clustering(
  p_inst, L = 125, k = k, num_routes = 100, info = info,
  top_percentile = .5, weigthed = FALSE
)
```

The routes are random, and some draws don’t give usable zones.
`rb_clustering()` then stops with an error, and you can try again. The
experiment made up to three attempts.

**2. Plan a route in each zone.**

``` r
routes <- starting_routes(inst, clust$zones, L)
plot(routes, inst)
```

<img src="man/figures/README-starting_routes-1.png" width="70%" />

**3. Update the routes in flight.** A surprise at one point changes what
the points nearby are expected to be worth, so each drone plans the rest
of its route again.

``` r
updated <- update_routes2(p_inst, clust$zones, L, k, routes, info)
plot(updated, inst)
```

<img src="man/figures/README-updated_routes-1.png" width="70%" />

There are also two heuristics that make zones without building routes
first, in `clustering()`. Here one of them improves its zones step by
step:

<figure>
<img src="analysis/local_search_animation.gif"
alt="Zones changing as the local search improves them" />
<figcaption aria-hidden="true">Zones changing as the local search
improves them</figcaption>
</figure>

## Results

The three ways of making zones were compared on the instance above, with
2 to 4 drones and 11 different total ranges. Each of these 33 cases was
simulated 50 times. **Zones built from routes collected 7% and 5% more
than the two heuristics**, and did best in 27 of the 33 cases.

| Zones made from                                      | Planned score | Score after updates |
|:-----------------------------------------------------|--------------:|--------------------:|
| Routes (`rb_clustering`)                             |           638 |                 663 |
| How much points tell about each other (`clustering`) |           602 |                 632 |
| Distance and profit (`clustering`)                   |           591 |                 619 |

Two things to keep in mind: this is a single instance, and the
route-based zones are the best of several runs per case, while the
heuristics ran once.

## Repository

- `R/`, `src/`: the package
- `inst/shiny-examples/`: small apps for exploring the algorithms
- `analysis/`: scripts, results and figures from the project. The
  scripts show how the experiment was done. Run them from that folder;
  some have paths from my own computer.

Related projects:
[sar-path-planning](https://github.com/Rosenkrands/sar-path-planning)
plans search and rescue routes, and
[zav](https://github.com/Rosenkrands/zav) uses zones to keep drones
apart.

## License

[MIT](LICENSE.md)
