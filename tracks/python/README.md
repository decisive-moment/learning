# Python foundations

**Goal:** Fluent, idiomatic Python for data work, so the tooling never gets in the way of the other tracks.
**Status:** 🟡 mostly done · **Builds on:** —

## Resources
- Python docs and tutorial: https://docs.python.org/3/tutorial/
- *Python for Data Analysis*, 3rd ed. (Wes McKinney), free online: https://wesmckinney.com/book/
- pandas user guide: https://pandas.pydata.org/docs/user_guide/

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

**Core language** ([py_basics](notebooks/py_basics.ipynb))
- [x] Types, control flow, functions, comprehensions
- [x] Modules and packages ([example_package](notebooks/example_package/))
- [x] Files and paths (`pathlib`)
- [ ] Classes and dataclasses
- [ ] Iterators, generators, context managers
- [ ] Type hints
- [ ] Testing with `pytest`

**NumPy** ([numpy_basics](notebooks/numpy_basics.ipynb))
- [x] Arrays, indexing, broadcasting
- [x] Structured arrays, sorting, saving and loading
- [ ] Vectorisation vs loops (performance intuition)

**pandas** ([pandas_basics](notebooks/pandas_basics.ipynb))
- [x] Series, DataFrame, Index, MultiIndex
- [x] Selection, aggregation, reshaping (pivot, melt)
- [x] Window functions, cumulative aggregates, moving averages
- [x] Joins
- [ ] Method chaining and `.pipe()` (your old to-do)
- [ ] What changed in pandas 3 (copy-on-write, string dtype, `[]` indexing on a Series)

**Other**
- [x] JSON and APIs ([working_with_json](notebooks/working_with_json_in_python.ipynb))
- [ ] Plotting with matplotlib (also covered in the [dataviz](../dataviz/README.md) track)

## Warm-ups
- `pandas_basics`: `ser2[2]` fails under pandas 3. Why, and what's the modern way?
- `pandas_basics`: some later cells only worked because of execution order. Make the notebook run top to bottom.
