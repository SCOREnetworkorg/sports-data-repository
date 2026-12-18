# Prep: electronic line calling in professional tennis

The data in `data/line_calling.csv` is published and maintained by Live Tennis API in a
dedicated repository, under CC BY 4.0:

- Source repository: <https://github.com/livetennisapi/tennis-line-calling>
- Archived release (version 1.0.1): <https://doi.org/10.5281/zenodo.24181456>
- Readable overview: <https://livetennisapi.com/data/tennis-line-calling>

Each row was built by reading a source page for one event, season and tour, and recording how
lines were called there. Tour press releases, tour rulebooks, tournament sites and major news
outlets were searched, with primary sources preferred. Every cited page was read before it was
cited. Rows the page did not support for that event and season were marked `inferred` or
`unknown`. The full method, the known gaps and the source list are in the source repository's
README.

## Validator

`validate.py` is the checker shipped with the source dataset. It needs Python 3.10 or later and
no extra packages. Run it from a directory that contains `data/line_calling.csv`:

```
python3 validate.py
```

It checks the header, the allowed values and the dates. It holds the list of every edition in scope.
So it reports a missing row, and rejects a row for an edition that was not played. It prints the
coverage counts and exits non-zero if any check fails.
