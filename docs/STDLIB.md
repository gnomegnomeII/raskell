# The Raskell Standard Library

Everything in `stdlib/` is written in Raskell itself and runs identically
on both implementations (the GHC VM and the native C compiler). Import a
package with a relative path:

```haskell
import ../stdlib/json
import ../stdlib/graph
```

Imports bring names directly into scope - there is no module-qualified
call syntax. Each package prefixes its top-level names (`heapPush`,
`st2NormalPdf`, `mx2Inverse`, ...) so packages can be mixed freely.

Every package below is covered by a golden test in `tests/cases/` that
runs on both engines with byte-identical output.

---

## ai - LLM chat helpers

Builds OpenAI-compatible chat requests and pure text utilities. The chat
client needs an API key and a base URL; everything else is offline.

- `systemMsg content`, `userMsg content`, `assistantMsg content` - message dicts.
- `conversation msgs` - `{"messages": ..., "turns": ...}`.
- `chatRequestBody model messages temperature` - JSON body string.
- `chatHeaders apiKey` - auth headers.
- `ai_chat baseUrl apiKey model messages` - POSTs and returns
  `{"ok", "text", "usage", "raw"}`.
- `estimateTokens text`, `fitsContext`, `truncateTokens`, `chunkText size`.
- `dot`, `norm`, `cosineSimilarity`, `normalizeVector`, `topK`,
  `mostSimilar query vectors` - embedding helpers.
- `fillTemplate`, `promptWith examples instruction` - prompt building.

```haskell
import ../stdlib/ai
msgs = [systemMsg "You are terse.", userMsg "Say hi."]
puts (conversation msgs).turns
```

## binary - byte-level encoding

Little- and big-endian codecs over byte lists, length-prefix framing,
hex dumps. Pairs with the `read_bytes`/`write_bytes`/`io_*_byte`
builtins.

- `u16/u24/u32/u64 bytes off`, `putU16/putU24/putU32/putU64 v`.
- `i16/i32 bytes off`, `putI16/putI32 v` - two's complement views.
- `beU16/beU32`, `putBeU32` - big-endian variants.
- `fromStr s`, `toStr bytes` - byte <-> text (single-byte chars).
- `frameBytes payload`, `unframeBytes bytes` - `[u16 len][payload]`.
- `joinBytes lists`, `hexDump bytes` - 16-byte rows with ASCII column.
- `mask8 b`, `byteAt bytes i`.

## json - JSON codec

- `json_parse text` - parses to dicts/lists/strings/numbers/bools/nil.
- `json_encode value` - compact JSON text.

```haskell
import ../stdlib/json
data = json_parse "{\"name\": \"raskell\", \"tags\": [\"fast\"]}"
puts data.name
```

## list - safe list utilities

- `headOr d xs`, `lastOr d xs`, `at xs i d` - total variants of head/last/index.
- `chunksOf n xs`, `windowsOf n xs` - grouping.
- `zipWith3 f a b c`, `pairwise xs`, `countIf pred xs`.
- `intersperse x xs`, `isPrefixOf pre xs`, `isSuffixOf suf xs`.

## math - numeric helpers

Series-based math (no libm dependency):

- `pi2 _`, `e2 _` - constants as functions.
- `exp2 x`, `logNat x`, `logBase2 x` - via range reduction + atanh series.
- `normAngle x`, `sin2`, `cos2`, `tan2` - Taylor series with reduction.
- `hypot`, `signum2`, `floorDiv`, `ceilDiv`, `clampRange`.
- `powInt`, `factorial2`, `choose`, `fibonacci` (fast doubling, exact).
- `gcd2`, `lcm2`, `primesUpTo` (sieve), `isPerfectSquare`.
- `degToRad`, `radToDeg`.

## matrix - basic linear algebra

Matrices are lists of row lists.

- `mat_transpose`, `mat_mul`, `mat_vec`, `mat_add`, `mat_sub`, `mat_scale`.
- `mat_identity n`, `mat_pow m k`, `mat_map`, `mat_apply`.
- `det2`, `det3` - fixed-size determinants.
- `rowEchelon`, `rank` - Gaussian elimination.
- `softmax`, `argmax`, `relu`, `sigmoid`, `mseLoss` - ML primitives.

## matrix2 - serious linear algebra

- `mx2Det` - cofactor for n<=4, pivoted LU above.
- `mx2Inverse` - Gauss-Jordan; nil when singular.
- `mx2Solve a b` - linear systems; `mx2SolveVecs`.
- `mx2LU`, `mx2Cholesky` (nil when not positive definite).
- `mx2EigenPower` - dominant eigenpair via power iteration + Rayleigh.
- `mx2Trace`, `mx2Transpose`, `mx2Mul`, `mx2MulVec`, `mx2Identity`, `mx2Pow` (incl. negative).
- `mx2Rank`, `mx2RREF`, `mx2IsSymmetric/Diagonal/Triangular/Identity/Invertible/Orthogonal`.
- `mx2GramSchmidt`, `mx2Kron`, `mx2Cofactor`, `mx2Adjugate`, `mx2Dot`.

## quantum - a quantum computing toolkit

Statevectors as lists of complex amplitudes (`[re, im]` pairs); gates as
matrices. Fully deterministic: measurement is argmax or seeded collapse.

- States: `zeroState`, `oneState`, `plusState`, `basisState n idx`,
  `uniformState2`, `kronState`, `probs`.
- Gates: `gateI/X/Y/Z/H/S/T`, `rxGate/ryGate/rzGate theta`.
- Two qubits: `kron2`, `applyGate2`, `cnotGate`, `czGate`, `swapGate`,
  `gateOnQ0/gateOnQ1`.
- Circuits: `bellPair a b`, `entangle`, `groverStep n idx psi`,
  `qft2`.
- Measurement: `measureIdx` (argmax), `sampleIdx psi seed` (seeded LCG),
  `probOf`.
- Analysis: `expectationZ`, `fidelity`, `expectationDiag`, `shannonBits`.

```haskell
import ../stdlib/quantum
g = groverStep 2 3 uniformState2   -- finds |11> in one iteration
puts (probs g)                     -- [0, 0, 0, 1]
```

## random - deterministic pseudo-randomness

A seeded LCG; the same seed always yields the same sequence.

- `advance seed`, `unit seed` - core generator, float in [0, 1).
- `randInt seed lo hi`, `ints seed n lo hi`, `floats seed n`.
- `choice seed xs`, `shuffle seed xs` (Fisher-Yates), `dice seed n sides`.

## stats - descriptive statistics

- `mean`, `variance`, `sd`, `quantile`, `medianOf`.
- `minOf`, `maxOf`, `rangeOf`.
- `covariance`, `correlation`, `linreg` - `{"slope", "intercept"}`.
- `zscore`, `normalize01`, `movingAvg`, `histogram`, `summarize`,
  `tableOf`, `mode`.

## stats2 - inferential statistics and distributions

Hand-rolled `st2Ln`/`st2Exp` (power-of-two reduction + series).

- Distributions: `st2BinomialPmf/CdfSmall`, `st2NormalPdf`,
  `st2NormalCdf` (Abramowitz-Stegun erf), `st2Erf`, `st2Bernoulli`,
  `st2UniformPdf`, `st2ExponentialPdf`, `st2PoissonPmf/CdfSmall`,
  `st2GeometricPmf`, `st2BinomialMean/Sd`.
- Tests: `st2TTest` (Welch), `st2ChiSquare`, `st2Pearson`,
  `st2Covariance`.
- Descriptives: `st2Percentile`, `st2Iqr`, `st2OutliersFence`,
  `st2ZScores`, `st2Skewness`, `st2Kurtosis`, `st2Median`, `st2Mode`,
  `st2Range`, `st2Midrange`, `st2MeanAbsDev`, `st2CoeffVar`,
  `st2HarmonicMean`, `st2GeometricMean`, `st2Quantiles`.
- Time series: `st2Ma`, `st2Ema`, `st2Diff`, `st2CumSum`, `st2Stderr`.
- Resampling: `st2SampleMean seed n`, `st2BootstrapMean xs iters seed`.

## strutil - string utilities

- `isPalindrome s`, `capitalize s`, `swapCase s`.
- `padStart n s ch`, `padEnd n s ch`.
- `removeChars s chars`, `countChar s c`.
- `truncate s n`, `repeatStr s n` (also in prelude).

## term - ANSI terminal control

Every function returns the escape string; compose or print directly.

- Attributes: `reset`, `bold`, `dim`, `italic`, `underline`.
- Foregrounds: `fgRed/fgGreen/fgYellow/fgBlue/fgMagenta/fgCyan/fgWhite/fgBlack c`,
  `fg color c` (256-color).
- Backgrounds: `bgRed ... bgWhite c`, `bg color c`.
- Cursor: `moveTo row col`, `moveUp/Down/Right/Left n`,
  `hideCursor`, `showCursor`.
- Clearing: `clearScreen`, `clearLine`, `clearToEnd`.
- Composites: `colorBar width`, `bar label value maxVal width`,
  `numbered lines`.

```haskell
import ../stdlib/term
puts (fgGreen "ok")
puts (bar "score" 42 50 20)
```

## struct - data structures

- Heap (binary min-heap): `heapNew`, `heapPush`, `heapPeek`, `heapPop`,
  `heapFromList`, `heapSize`, `heapSortedList`.
- LRU cache: `lruNew cap`, `lruGet cache key` -> `{"val", "cache"}`,
  `lruPut`, `lruKeys`, `lruSize`.
- Union-find: `ufNew n`, `ufFind`, `ufUnion`, `ufConnected`, `ufGroups`.
- Trie: `trieNew`, `trieInsert`, `trieContains`, `trieStartsWith`.
- BST: `bstNew`, `bstInsert`, `bstContains`, `bstMin`, `bstMax`,
  `bstToList`, `bstSize`.
- Bitset: `bitNew n`, `bitSet`, `bitClear`, `bitTest`, `bitCount`, `bitFlip`.
- Ring deque: `dqNew n`, `dqPushLeft/Right`, `dqPopLeft/Right` ->
  `{"val", "dq"}`, `dqToList`.

## sortlib - sorting and searching

- Sorts: `srtQuicksort`, `srtMergesort`, `srtHeapsort`, `srtInsertion`,
  `srtSelection`, `srtBubble`, `srtRadix` (non-negative ints).
- Merging: `srtMerge` (two sorted lists).
- Searching: `srchBinary`/`srtBinarySearch`, `srtLowerBound`,
  `srchUpperBound`, `srtIsSorted`, `srtDedupeSorted`, `srtTopK`.
- Predicates: `srchFirstTrue pred xs`, `srchLastTrue`.
- Algorithms: `srchMaxSubarrayKadane` -> `{"sum","start","end"}`,
  `srchLongestRun` -> `{"len","val","start"}`, `srchTwoSum xs target`
  -> indices or `[-1,-1]`, `srchExponential`, `srchJump`.

## ml - machine learning

All algorithms deterministic (seeded LCG where randomness is needed).

- k-means: `kmFit points k iters seed` -> `{"centers","assign","iters"}`,
  `kmDist`, `kmAssign`, `kmMean`, `kmInertia`, `kmAvgDist`.
- k-NN: `knnClassify points labels query k`, `knnDistances`, `knnNearest`.
- Decision tree (ID3): `dtEntropy`, `dtInfoGain`, `dtBuild rows labels
  features maxDepth`, `dtClassify`, `dtPredict`, `dtTreeDepth`,
  `dtLeafCount`.
- Naive Bayes (text): `nbTrain docs labels`, `nbWordProbs`,
  `nbClassify model words`, `nbClassifyDocs`, `nbMargin`.
- Linear regression (gradient descent): `lrFit xs ys lr iters` ->
  `{"slope","intercept"}`, `lrPredict`, `lrMse`, `lrR2`, `lrRmse`.
- Logistic regression: `lgSigmoid`, `lgFit xs ys lr iters`, `lgPredict`,
  `lgAccuracy`, `lgLoss`.
- Evaluation: `cmBuild preds actuals classes`, `cmAccuracy`,
  `cmPrecisionRecall`, `mlSplit data frac seed`.

```haskell
import ../stdlib/ml
model = lrFit [1.0, 2.0, 3.0, 4.0] [2.0, 4.0, 6.0, 8.0] 0.01 200
puts (lrPredict model 5.0)   -- ~10
```

## graph - graph algorithms

Graphs are dicts `node => [neighbors]`; weighted variants take a separate
weights dict keyed `"u|v"`.

- Building: `gAddEdge`, `gAddEdgeDir`, `gNodes`, `gNeighbors`,
  `gReverseDir`, `gEdgeCount`, `gDensity`.
- Traversal: `gBfs`, `gDfs`, `gDistances` (hop counts),
  `gShortestPathHop`.
- Weighted: `gDijkstra graph weights start`, `gDijkstraPath`.
- Directed: `gTopoSort` (Kahn; `[]` on cycle), `gHasCycleDir`,
  `gInDegree`, `gOutDegree`.
- Structure: `gComponents`, `gConnected`, `gHasCycleUndir`,
  `gIsBipartite` (2-color BFS), `gIsComplete`, `gIsTree`,
  `gClusteringCoef`, `gDegree`, `gAverageDegree`, `gMaxDegreeNode`,
  `gCommonNeighbors`, `gSelfLoopNodes`.
- MST: `gKruskal nodes edges` (edges are `[u, v, w]`), `gPrim graph
  weights start`.

## text - text processing

- Similarity: `txLevenshtein a b`, `txLevenshteinRatio`.
- Phonetics: `txSoundex word`.
- NLP-ish: `txNgrams n words`, `txBigrams`, `txWordFreq text`,
  `txTopWords text k`, `txSentences text`.
- Casing: `txCamel`, `txSnake`, `txKebab`, `txTitle`, `txSwapCase`.
- Cleaning: `txAlphaOnly`, `txCollapseWs`, `txStripAccentsLite`? no -
  `txTruncate s n suffix`, `txEllipsize`.
- Layout: `txWrap text width`, `txJustCenter/Left/Right s w`.
- Queries: `txCountVowels`, `txIsPalindrome`, `txReverseWords`,
  `txCharsFreq`, `txFirstUniqueChar`.
- Ciphers: `txRot13`, `txCaesar s k`, `txVigenere s key`.

## encoding - encodings and ciphers

- `encUrlEncode s`, `encUrlDecode s` (percent encoding).
- `encHtmlEscape s`, `encHtmlUnescape s`.
- `encBase32 s` (RFC 4648, `=` padding).
- `encRot13 s`, `encXorCipher s key`.
- `encMorseEncode s` (letters + digits).
- `encRunLengthEncode s`, `encRunLengthDecode s`.

Note: native strings are C strings, so cipher output containing NUL
truncates on the native engine; keys producing printable output are safe.

## jsonpath - querying JSON-like dicts

- `jpGet data "a.b.0.c"` - dot path with integer list indices.
- `jpSet data path v`, `jpDelete data path`, `jpHas data path`.
- `jpQuery data "$.a.b"` - accepts the leading `$.`.
- `jpCollect data path` - wildcard `*` segment collects all matches.
- `jpPaths data`, `jpLeaves data`.

## csv - comma-separated values

- `csvParse text` - rows of row-lists; quoted fields, `""` escapes, CRLF.
- `csvRowParse line`, `csvEncode rows` (proper quoting).
- `csvToDicts rows` (first row = header), `csvFromDicts dicts header`.
- `csvColumns rows n`, `csvSumColumn text colIdx`.

## ini - INI configuration

- `iniParse text` - `section => (key => value)`; `;` and `#` comments.
- `iniGet ini section key`, `iniSet ini section key v`, `iniHas`.
- `iniSections ini`, `iniEncode ini`.

## templ - templates

- `tplRender template vars` - `{{name}}` substitution; missing -> "".
- `tplRenderStrict` - missing variable throws.
- `tplLoop template itemName listName vars` -
  `{{#each listName}}...{{itemName}}...{{/each}}`.
- `tplIf template condName vars` - `{{#if condName}}...{{/if}}`.
- `tplEscapeHtml s`, `tplRenderAll`.

## diff - line diffing

- `dfLcs a b` - longest common subsequence (lists of strings).
- `dfDiffLines a b` - `" "`/`"-"`/`"+"` tagged rows.
- `dfDiffStat a b` - added/removed counts.
- `dfSimilarity a b` - 0..1.

## dyn - dynamic objects and classes

Classes are tagged dicts (`__class => true`); `dyn.rhs` builds and inspects
them at runtime. See the "Block Composition & Dynamic Ergonomics" section
of LANGUAGE.md for the prelude-level composition helpers (`pipe`, `tap`,
`juxt`, ...) that live alongside this package.

- `is_class?(x)` - true if x is a class dict.
- `is_object?(x)` - true if x is a class instance.
- `class_name_of obj` - immediate class name (via `to_s`); throws otherwise.
- `dyn_class name methods` - class from `[name, block]` pairs.
- `dyn_class_extends name parent methods` - same, with superclass.
- `with_methods d methods` - dict record plus block entries.
- `class_methods cls` - own method/attr names, definition order.
- `parent_class cls` - superclass or nil.
- `class_ancestors cls` - ancestor names, nearest first.
- `class_has_method? cls name` - own or inherited.

## datetime - dates and calendars

Proleptic Gregorian; dates are `[y, m, d]`.

- `dtLeap y`, `dtDaysInMonth y m`, `dtValid y m d`.
- `dtToDays`/`dtFromDays` - days-since-epoch conversion.
- `dtAddDays date n`, `dtDiffDays a b`, `dtBetweenInclusive a b`.
- `dtWeekday y m d` (0=Sunday), `dtWeekdayName`, `dtMonthName`.
- `dtFormat` ("YYYY-MM-DD"), `dtParse`.
- `dtAddMonths date n` (clamps to month end), `dtEndOfMonth`, `dtQuarter`.
- `dtNextWeekday date targetWeekday`, `dtAge born today`.
- `dtJulianDay y m d` (JDN), `dtEaster y` (Anonymous Gregorian).

## geometry - 2D geometry

Points are `[x, y]` pairs; own Taylor trig (`geoCos/geoSin/geoAtan`).

- `geoDist`, `geoDist2`, `geoMidpoint`, `geoTranslate`, `geoRotate`.
- `geoSegmentIntersect a b c d`, `geoSegLength`, `geoAngleBetween`.
- `geoPolygonArea` (shoelace), `geoPolygonPerimeter`, `geoCentroid`,
  `geoPointInPolygon` (ray cast), `geoIsConvex`.
- `geoConvexHull` (Andrew monotone chain).
- `geoClosestPair pts` -> `[d, i, j]` (brute force).
- `geoCircleCenter3 a b c` (circumcenter; nil if collinear),
  `geoTriangleArea3`.
- `geoBresenham a b` (integer line), `geoManhattan`, `geoChebyshev`.

## units - unit conversion

Factor tables per category; `unConvert v fromUnit toUnit category`.

- Categories: `length`, `mass`, `time`, `data` (decimal + binary),
  `pressure`, `energy`.
- Helpers: `unLength`, `unMass`, `unTime`, `unData`, `unPressure`,
  `unEnergy`.
- Temperature: `unTempC2F`, `unTempF2C`, `unTempC2K`, `unTempK2C`,
  `unTempF2K`, `unTempK2F`.
- `unFormat v from to`.

## ledger - money math

Money is integer cents everywhere; no float drift.

- `ledMoney dollars` (rounds half-even), `ledCents` -> "d.cc".
- `ledAdd`, `ledSub`, `ledMulRate`, `ledSplitEven cents n`.
- `ledCompound principalCents annualRatePct years` (per-year rounding).
- `ledAmortize principalCents monthlyRatePct months` -> per-month dicts.
- `ledNpv ratePct cashflows`, `ledIrr cashflows` (bisection).
- `ledSimpleInterest`, `ledAprToMonthly`, `ledMonthlyPayment`.
- `ledLedger entries` -> totals by category, `ledBalance`.

## compress - compression and checksums

- RLE: `rleEncode s` -> `[char, count]` pairs, `rleEncodeS s` -> "a3b2"
  string style, `rleDecodeS`, `rleEncodeList`, `rleDecodeList`.
- Huffman: `hufBuild text` (deterministic tie-break by char),
  `hufCodes`, `hufEncode`, `hufDecode`, `hufSizeBits`, `hufRatio`.
- Checksums: `crc16 bytes` (CRC-16-CCITT; "123456789" = 0x31C3),
  `checksumSum bytes` (mod 65536).

## bigint - arbitrary-precision integers

Numbers are `[sign, limb-list]` with base-10000 little-endian limbs -
unbounded by Int64.

- `biFromInt`, `biFromStr`, `biToStr`, `biNeg`, `biAbs`, `biCmp`.
- `biAdd`, `biSub`, `biMul` (schoolbook), `biMulKaratsuba`.
- `biDivMod`, `biDiv`, `biMod` (floor semantics, negative-safe).
- `biPow`, `biModPow`, `biModInverse` (Fermat) / `biModInverse2` (general),
  `biExtendedGcd`, `biGcd`, `biLcm`, `biGcdList`, `biLcmList`.
- `biFactorial`, `biFibonacci` (exact), `biFibonacciMod` (fast doubling).
- `biSqrt` (Newton), `biIsPrime`, `biPrimeFactors`, `biPrimesUpTo`,
  `biNextPrime`, `biTotient`, `biDivisors`, `biSumDivisors`,
  `biPerfectSquare`, `biBinomial`, `biCatalan`, `biCRT2`.
- `biFromBaseStr`/`biToBaseStr` (bases 2-36), float bridge.

```haskell
import ../stdlib/bigint
puts (biToStr (biFactorial 30))   -- 265252859812191058636308480000000
puts (biToStr (biFibonacci 200))  -- exact, beyond Int64
```

## rational - exact fractions

Fractions are `[num, den]` with den > 0, normalized by gcd.

- `ratMake n d`, `ratFromInt`, `ratReciprocal`.
- `ratAdd`, `ratSub`, `ratMul`, `ratDiv`, `ratPow`.
- `ratEq`, `ratLt`, `ratCmp`, `ratFloor`, `ratCeil`.
- `ratToFloat`, `ratSqrtFloat`, `ratMediant`.
- `ratToStr` ("n/d"), `ratToDecimal`, `ratIsTerminating`.
- `ratContFrac x depth`, `ratFromContFrac`, `ratContFracFloat`,
  `ratPiApprox`, `ratHarmonic`, list sums/means, `ratToBig`.

```haskell
import ../stdlib/rational
puts (ratToStr (ratMake 355 113))          -- 355/113
puts (ratToStr (ratMul (ratMake 1 3) (ratMake 3 1)))   -- 1/1
```

## complex2 - complex numbers

Complex as `[re, im]`; own Taylor trig (`cxCos/cxSin/cxAtan/cxExpReal/
cxLnReal`) with argument halving and range reduction.

- `cxAdd`, `cxSub`, `cxMul`, `cxDiv`, `cxScale`, `cxInv`, `cxNeg`,
  `cxConj`, `cxNormalize`, `cxDist`, `cxLerp`, `cxDotReal`, `cxCrossReal`.
- `cxAbs`, `cxArg`, `cxFromPolar`, `cxToPolar`.
- `cxExp`, `cxLn`, `cxPow`, `cxSqrt`, `cxLog10`.
- `cxCos`, `cxSin`, `cxTan`, `cxTanh`, `cxSinh`, `cxCosh`, plus real
  variants `cxCosReal/cxSinReal/cxAtan/cxExpReal/cxLnReal`.
- `cxPolyEval`, `cxPolyDeriv`, `cxRootsOfUnity`, `cxDft`, `cxIdft`.
- `cxToStr` via sprintf "%.4f".

## calculus - numerical calculus

- Derivatives: `calDerivative f x` (central difference),
  `calSecondDeriv`.
- Integration: `calTrapezoid`, `calSimpson`, `calSimpson38`,
  `calSimpsonRich`, `calRomberg`, `calMidpoint`, `calArcLength`,
  `calIntegral2D`, `calSumSeries`, `calSumSeriesTol`.
- Roots: `calNewton f df x0 iters`, `calBisection f a b iters`,
  `calSecant`, `calFixedPoint`, `calFixedPointDamped`.
- ODEs: `calRK4 f x0 y0 h steps` (dy/dx = f x y), `calEuler`,
  `calRK4Trajectory`, `calEulerTrajectory`.
- Interpolation: `calLagrangeInterp points x`, `calLerp`,
  `calSplineEval` (piecewise linear).

---

## maybe - Option and Result

No new syntax: an Option is `nil` (None) or `{"some": v}` (Some); a Result
is `{"ok": true, "value": v}` or `{"ok": false, "error": e}`.

- Options: `optSome`, `optNone`, `optFrom`, `optIsSome/IsNone`,
  `optGet o d`, `optMap`, `optFlatMap`, `optFilter`, `optOrElse`,
  `optToList`, `optFromList`, `optZip`, `optAll`, `optFind pred xs`,
  `optFindIndex`, `optChain v fs` (pipeline chaining), `safeHead`,
  `safeTail`, `safeIndex`, `safeDivOr`.
- Results: `resOk`, `resErr`, `resIsOk/IsErr`, `resMap`, `resFlatMap`,
  `resMapError`, `resGetOrElse`, `resToList`, `resFromOption`,
  `resToOption`, `resAll rs` (all-or-nothing), `resPartition`
  (`{"oks", "errs"}`), `resFirstOk`.

```haskell
import ../stdlib/maybe
attemptDiv a b = if b == 0 then resErr "div by zero" else resOk (a / b)
puts (resGetOrElse (attemptDiv 10 0) (0 - 1))   -- -1
```

## path - path manipulation

Forward-slash paths, pure string work.

- `pIsAbsolute`, `pNormalize` (collapses `.`/`..`/`//`), `pParts`,
  `pSegments`, `pDepth`.
- `pDirname`, `pBasename`, `pFileName`, `pExt`, `pStem`, `pSwapExt`.
- `pJoin a b`, `pParentCount path n`, `pHasExt path ext`.

## validate - input validation

A validator is `value -> bool`; `vAll` composes them into a report.

- Presence/length: `vRequired d key`, `vNonEmpty`, `vMinLen`, `vMaxLen`,
  `vLenBetween`.
- Numbers: `vInRange`, `vIntInRange`, `vPositive`, `vNonNegative`,
  `vIsEven`, `vIsOdd`.
- Strings: `vEmail`, `vDigits`, `vNoWhitespace`, `vStartsWith`,
  `vEndsWith`, `vMatchesAny`, `vOneOf`, `vNoneOf`.
- Composition: `vAll fields d` -> `{"ok", "errors", "checked"}`,
  `vCountErrors`, `vFirstError`, `vMergeErrors`.

## Golden tests

`tests/run_tests.sh` runs every case through the VM;
`tests/run_native.sh` runs them through `raskellcc` and diffs against the
same expected files. A case passes only when both engines produce
byte-identical output. When adding a package, add its golden the same
way: generate with the VM, verify against the native build, and keep
values away from float formatting ties (see docs/ROADMAP.md known quirks).
