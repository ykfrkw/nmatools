# nmatools — repo notes for Claude

## Look and feel is shared with pmatools

The `cinema()` app (`inst/app/`) shares its visual design with its sibling
[pmatools](https://github.com/ykfrkw/pmatools) (pairwise MA, `shiny/`). The single source
of truth is pmatools' [`docs/DESIGN.md`](https://github.com/ykfrkw/pmatools/blob/main/docs/DESIGN.md);
this repo's `docs/DESIGN.md` only points there and lists nmatools-only differences.
Read both before touching `inst/app/www/*.css` or `bs_theme()` in `inst/app/app.R`.
