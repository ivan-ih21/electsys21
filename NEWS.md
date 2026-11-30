# electsys21 (development version)

* `print()` and `summary()` of all voting results use one shared, more
  compact console layout. Column widths now follow the cell contents, and
  the settings line under the title is wrapped (to at most 80 characters, or
  the console width if narrower) instead of stretching the table. Numbers and
  percentages are right-aligned. Only the console output changes; the returned
  result objects are unchanged.

# electsys21 0.1.0

* Initial release.
* Voting methods for ranked, rated and approval ballots: the D21 (with and
  without minus votes), first-past-the-post, two-round runoff, instant
  runoff, the Borda count, approval voting, majority judgement and the
  Condorcet method.
* Automatic detection of ballot input type (ranking, cardinal utilities,
  approvals and scores), configurable tie-breaking and tidy summaries of
  the results.
* Ballot generators for simulation: `gen_ranks()`, `gen_utilities()` and
  `gen_approvals()`.
