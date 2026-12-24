# pointcoralstudio

pointcoralstudio is the companion of
[pointcoral](https://el-cordero.github.io/pointcoral/). It takes photoquadrats
from point count to results with the mouse. Everything stays on your computer.

**It is still in development**, so things may change between versions.

<img src="man/figures/app.jpg" alt="A photoquadrat with its labeled points, the photo list, and the label list." width="100%" />

## Installation

```r
# install.packages("pak")
pak::pak("el-cordero/pointcoral")
pak::pak("el-cordero/pointcoralstudio")
```

## Use

```r
pointcoralstudio::open_studio()
```

In RStudio you can also choose **Open pointcoralstudio** from the Addins menu.
There are two sample photos to try it with. See the
[website](https://el-cordero.github.io/pointcoral/articles/studio.html).

- Import points from CPCe, CoralNet, or a table from any other program, or place
  new ones.
- Label, move, flag, and add notes to points. Every change is saved, and can be
  undone.
- Outline colonies, with or without a scale.
- Decide your own categories.
- See what still needs attention.
- Line up overlapping transect photos.
- Write an Excel workbook, a chart, and a report.

The project is a folder that also works in a script with
`pointcoral::open_project()`.

## Citation

Run `citation("pointcoralstudio")`.
