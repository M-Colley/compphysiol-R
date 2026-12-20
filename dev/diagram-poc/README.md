# Model diagram proof of concept

Can a compartment model scheme be drawn from R automatically, with no manual
layout, in the console and in HTML and PDF documents? This folder answers that
question for a plain node/edge graph. It does not use `CompartmentModel`; how
model components map to boxes and arrows is a separate question.

Branch: `poc/model-diagram`. Not part of the package: `dev/` is listed in
`.Rbuildignore`.

## Files

- `diagram.R`: two toy graphs, `as_dot()` (graph to Graphviz DOT text) and
  `plot_as_graphviz()` (rendering).
  - `toy_small()` covers the hard cases: compartments drawn as containers
    around molecules, a source and a sink, two parallel edges between the same
    pair, and a reaction with two products drawn through a junction node.
  - `toy_wholebody()` has 14 compartments with 2 molecules each, portal
    circulation, hepatic metabolism and renal elimination.
- `diagram-poc.qmd`: renders everything to HTML and PDF.

## Running it

At the console, from the repository root so that renv is active:

```r
source("dev/diagram-poc/diagram.R")
plot_as_graphviz(toy_wholebody())                    # widget in the viewer
plot_as_graphviz(toy_small(), file = "small.pdf")    # also .svg, .png
```

Quarto runs R in the document's folder, where renv is not activated, so pass
the renv library explicitly:

```sh
cd dev/diagram-poc
R_LIBS="$(cd ../.. && Rscript -e 'cat(renv::paths$library())' | tail -1)" \
  quarto render diagram-poc.qmd    # renders to HTML and PDF
```

## Results

| Route | Console | HTML | PDF | Image file |
|---|---|---|---|---|
| `DiagrammeR::grViz()` widget, with DiagrammeRsvg + rsvg for static output | yes | yes | yes, no browser needed | yes |
| Quarto `{dot}` block (dropped) | no | yes | needs Chrome | no |
| mermaid via DiagrammeR or a Quarto `{mermaid}` block (dropped) | yes | yes | needs Chrome | needs Chrome |

- **Graphviz was chosen** for its features and looks, and because it is the
  only option that gives static output without a browser. The mermaid version
  is in commit 9fdfbd9.
- **The small graph looks clean.** Every hard case renders well.
- **The whole-body graph is a fan.** Arterial blood fans out to every organ:
  fine for a quick look, but not a textbook PBPK figure. Options for later:
  rank constraints that put arterial and venous blood at the top and bottom,
  or filtering by molecule.

## Dependencies if this goes into the package

- **Imports:** nothing new. Generating DOT text needs only base R.
- **Suggests:**
  - `DiagrammeR`: the widget. It also contains the `viz.js` that DiagrammeRsvg
    uses. It is heavy, with about 70 recursive dependencies.
  - `DiagrammeRsvg`: DOT to SVG through V8.
  - `rsvg`: SVG to PNG or PDF. Needs librsvg2 on Linux.
  - `knitr`: a `knit_print()` method, registered with
    `@exportS3Method knitr::knit_print`.

  Check each with `requireNamespace()` and give a clear error message. Guard
  tests with `skip_if_not_installed()` and examples with
  `if (requireNamespace(...))`.

## Next step

Design how `CompartmentModel` components map to the graph, using the
`compphysiol-concept-review` skill. Open questions are tracked in GitHub issue #28.
