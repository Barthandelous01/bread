BREAD
=====

I bake a lot of bread, that require two things:
1. Careful planning of timing, and
2. Exact percentage-based measurements.

This tool can:
- [X] Scale ingredients to any desired loaf size and weight
- [ ] Correctly incorporate levain or sourdough formulas
- [ ] Calculate arbitrary flour mixtures
- [ ] Specify times for each step as offsets from a start time
- [ ] Substitute in amounts from the recipe to the output steps
- [ ] Supports simple formulas in substitutions (for say, half the flour in
      one step and half later).

The example (and non-bread) file test.bread is an example of the file semantics.
The actual parser is in src/Recipe.hs, and the interface and most of the
(remarkably simple) baker's math is in src/Main.hs.

