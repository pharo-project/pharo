# PR #20515 (ToleranceBinnedBased): plan

Branch `ToleranceBinnedBased`, loaded in the image on port 3000.

## Already done (commit 033ebce)

- Merged Pharo15 into the PR branch (conflict: kept the deletion of `CoResultSetAdditionalTest`).
- Restored `OSSDL2BackendWindow>>stopTextInput` (removed by mistake; `OSWindow>>stopTextInput` still sends it).
- `CoSubsequenceBin class>>scoreForCandidate:token:` rejects candidates with `includesInOrder: token caseSensitive: false` before the dynamic programming (about 6 times cheaper than the full scoring).

## To do, in this order

1. **Fix the two failing tests first**, finding the real cause in the running image (no skip, no expected failure):
   - `CoCompletionEngineTest>>testCmdCtrlRight`: `CoCaseSensitiveBeginsWithFilter>>accepts:` receives a `Context` (`Context >> #contents` not understood).
   - `CoCompletionEngineTest>>testTabInsertsUpToNextWord`: assertion fails after the second tab.

2. **Bin order: begins-with, then tolerance, then subsequence** in `CoBinnedResultSet>>initialize`.
   Typo matches are precise, abbreviation matches are fuzzy: with subsequence first, `degree` fell to 7th place for `dgre`.
   Add a test that pins the order (an entry accepted by both bins).

3. **Subsequence bin: camel case only (Rule 2)**.
   - The first letter must match (case ignored).
   - An uppercase token letter must be at a word start in the candidate (camel-case hump, after `_`, after a digit).
   - A lowercase token letter may also directly follow the previous matched letter.
   - The existing score (`letterScoreAt:in:for:after:`) orders the bin.
   - Expected on the image globals: `dgr` gives 0, `BlL` gives 0, `SPB` about 42 (with `SpPresenterBuilder`), `RSB` about 17, `OrdC` gives `OrderedCollection` and `OrderedCollectionTest`.

4. **Abbreviation matching on by default** (`CoSubsequenceBin abbreviationMatchingEnabled`, setting default value), **if** completion stays under 50 ms per keystroke after step 3.
   Measured before Rule 2: 30–48 ms on, 17–22 ms off. If over 50 ms, keep the wide first-letter scan for global names only, not for selectors (`CoGlobalSelectorFetcher>>entriesDo:`).

5. **Narrow only when the new token extends the old one** in `CoBinnedResultSet>>replaceFilterWith:`: narrow when `newToken beginsWith: oldToken`, otherwise un-narrow.
   - Bug: `SpPrese` → `SpPresn` narrows (lengths only compared). `CoNarrowHistoryFetcher` keeps its cached results (the tolerance bin accepts them for both tokens), while `CoFetcher>>filter:` resets the inner fetchers (not a prefix extension), so `CoAvoidRepeatedFetcher` forgets what it produced: every entry appears twice.
   - Test: type `SpPr`, `SpPre`, `SpPres`, `SpPrese`, `SpPresn` key by key and compare with a fresh fetch on `SpPresn`.
   - The tolerance narrowing concern (option B) is dropped: with the real fetchers, narrowing gives the same results as a fresh fetch (`dgr`→`dgree`, `Ord`→`OrdrdCol`, `as`→`asOrdrC` checked).

6. **Case sensitivity**:
   - "Case Sensitive" default becomes `false` (`NECPreferences class>>settingsOn:` and the initial value of `caseSensitive`).
   - Begins-with and tolerance bins honor the preference: test both values.
   - The subsequence bin ignores the preference: it always matches regardless of case and uses case only to tell humps (Rule 2); keeps `includesInOrder: token caseSensitive: false`.

7. **Cleanup**:
   - Remove `CoBinnedResultSet class>>sorterClass`, `sorterClass:`, the `SorterClass` class variable and `onContext:fetcher:`, after the image shows no callers; deprecate instead if it shows any.
   - `CoBinnedResultSet class>>demoEntries`: use `CoEntry` instead of the deprecated `NECEntry`.
   - Update the class comments of `CoBinnedResultSet`, `CoSubsequenceBin`, `CoToleranceBin`, and `CoBinsFilter class>>instanceOnAs`: bin order, Rule 2, narrowing only on extension, abbreviation default, case handling.

8. Run `HeuristicCompletion-Tests`, `NECompletion-Tests`, `Collections-Strings-Tests` in the image (with abbreviation matching on and off), then commit through Iceberg.

## Background facts

- Tolerance budget: `floor(0.4 * token size)` edits, from 4 characters (`CoToleranceBin minimumTokenSize`); the first character is never an edit.
- `1 dgr` showing `degree` in another image came from the completion history heuristic, not from the bins.

## Ways of working

- Read, explore and test code through the running Pharo image (MCP tools, live objects), not grep on the `.st` files.
- Commit through Iceberg (`repository_commit`), not raw git; after any unavoidable raw git step, align Iceberg (`repository_head_adopt` / `repository_reload`).
