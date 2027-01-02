"
I am the bin of the approximate matches of the completion token, for typos such as `drgee` for `degree`. I compare the token with the start of each entry, cut to the token size, using the Damerau-Levenshtein distance (substitution, insertion, deletion and transposition), and accept up to `rate × token size` edits. I keep my entries sorted from the closest to the farthest, then alphabetically. See `CoResultBin` for my life cycle.

## Examples

```
CoToleranceBin instanceOnMistypedDegree
```

## Design Rationale

- Only the start of the entry counts: the untyped rest of a name is irrelevant to what was typed so far.
- I reject entries with a different number of colons than the token, so that keyword selectors keep their arity.
- I accept nothing for tokens shorter than `minimumTokenSize` (4 by default): on 3 characters one edit is a third of the token, so `BlL` would match every name starting with `Bl` plus any letter.

## Usage

I have my own settings: `enabled:`, `rate:` and `minimumTokenSize:`. Set them before my result set reads its first entry. Their defaults are on the class side: `enable` and `disable` (enabled by default), `rate:` (0.4), `minimumTokenSize:` (4) and `reset`. Disabling me keeps my rate. Changing a default applies to the bins created after it.

## Implementation Notes

- The distance computation stops as soon as a row exceeds the allowed number of edits.
- The scores of my entries are kept by `CoResultBin>>insert:score:before:`, so adding an entry does not sort the others again.
"
Class {
	#name : 'CoToleranceBin',
	#superclass : 'CoResultBin',
	#instVars : [
		'enabled',
		'rate',
		'minimumTokenSize'
	],
	#classVars : [
		'Enabled',
		'MinimumTokenSize',
		'Rate'
	],
	#category : 'HeuristicCompletion-Model-Core',
	#package : 'HeuristicCompletion-Model',
	#tag : 'Core'
}

{ #category : 'algorithms' }
CoToleranceBin class >> damerauLevenshteinPrefixDistanceOf: token in: candidate maxDistance: maxDistance [
	"Answer the smallest optimal string alignment distance between token and a prefix of candidate at least as long as token (or candidate itself when it is shorter), or nil when it exceeds maxDistance.
	A letter missing from the token then costs one edit (dgree for degree), instead of shifting all the letters after it.
	Shorter prefixes are left out: otherwise dropping the last typed letters would count as an edit, and BlL would match every name starting with Bl."

	| previousRow currentRow twoRowsBack minInRow cost value |
	previousRow := (0 to: candidate size) asArray.
	twoRowsBack := previousRow.
	1 to: token size do: [ :i |
		currentRow := Array new: candidate size + 1.
		currentRow at: 1 put: i.
		minInRow := i.
		1 to: candidate size do: [ :j |
			cost := (token at: i) = (candidate at: j)
				        ifTrue: [ 0 ]
				        ifFalse: [ 1 ].
			value := ((currentRow at: j) + 1 min: (previousRow at: j + 1) + 1) min: (previousRow at: j) + cost.
			(i > 1 and: [ j > 1 and: [ (token at: i) = (candidate at: j - 1) and: [ (token at: i - 1) = (candidate at: j) ] ] ]) ifTrue: [
				value := value min: (twoRowsBack at: j - 1) + 1 ].
			currentRow at: j + 1 put: value.
			minInRow := minInRow min: value ].
		minInRow > maxDistance ifTrue: [ ^ nil ].
		twoRowsBack := previousRow.
		previousRow := currentRow ].
	value := (previousRow copyFrom: (token size min: candidate size) + 1 to: previousRow size) min.
	^ value > maxDistance
		  ifTrue: [ nil ]
		  ifFalse: [ value ]
]

{ #category : 'default values' }
CoToleranceBin class >> defaultMinimumTokenSize [
	"Answer 4: on 3 characters one edit is a third of the token, so BlL matched every name starting with Bl plus any letter (BlAnimation...). Shorter tokens are left to the begins-with and subsequence bins."

	^ 4
]

{ #category : 'default values' }
CoToleranceBin class >> defaultRate [

	^ 0.4
]

{ #category : 'configuration' }
CoToleranceBin class >> disable [

	self enabled: false
]

{ #category : 'configuration' }
CoToleranceBin class >> enable [

	self enabled: true
]

{ #category : 'configuration' }
CoToleranceBin class >> enabled [

	^ Enabled ifNil: [ Enabled := true ]
]

{ #category : 'configuration' }
CoToleranceBin class >> enabled: aBoolean [

	Enabled := aBoolean
]

{ #category : 'class initialization' }
CoToleranceBin class >> initialize [

	self reset
]

{ #category : 'instances' }
CoToleranceBin class >> instanceOnMistypedDegree [

	<sampleInstance>
	| bin |
	bin := self new.
	self addDemoEntriesTo: bin.
	^ bin
]

{ #category : 'configuration' }
CoToleranceBin class >> minimumTokenSize [

	^ MinimumTokenSize
]

{ #category : 'configuration' }
CoToleranceBin class >> minimumTokenSize: anInteger [

	MinimumTokenSize := (anInteger ifNil: [ self defaultMinimumTokenSize ]) max: 1
]

{ #category : 'configuration' }
CoToleranceBin class >> rate [

	^ Rate
]

{ #category : 'configuration' }
CoToleranceBin class >> rate: aNumber [

	Rate := ((aNumber ifNil: [ self defaultRate ]) max: 0) min: 1
]

{ #category : 'class initialization' }
CoToleranceBin class >> reset [

	self enable.
	Rate := self defaultRate.
	MinimumTokenSize := self defaultMinimumTokenSize
]

{ #category : 'testing' }
CoToleranceBin >> accepts: anEntry for: aFilter [

	^ (self scoreOf: anEntry for: aFilter) isNotNil
]

{ #category : 'adding' }
CoToleranceBin >> add: anEntry for: aFilter [
	"Keep the approximate matches ordered from the closest to the farthest, then alphabetically."

	self 
		insert: anEntry 
		score: (self scoreOf: anEntry for: aFilter) 
		before: [ :score :other | score < other ]
]

{ #category : 'accessing' }
CoToleranceBin >> enabled [

	^ enabled
]

{ #category : 'accessing' }
CoToleranceBin >> enabled: aBoolean [

	enabled := aBoolean
]

{ #category : 'initialization' }
CoToleranceBin >> initialize [

	super initialize.
	enabled := self class enabled.
	rate := self class rate.
	minimumTokenSize := self class minimumTokenSize
]

{ #category : 'testing' }
CoToleranceBin >> matchesBeyondPrefix [

	^ enabled
]

{ #category : 'accessing' }
CoToleranceBin >> minimumTokenSize [

	^ minimumTokenSize
]

{ #category : 'accessing' }
CoToleranceBin >> minimumTokenSize: anInteger [

	minimumTokenSize := anInteger max: 1
]

{ #category : 'accessing' }
CoToleranceBin >> rate [

	^ rate
]

{ #category : 'accessing' }
CoToleranceBin >> rate: aNumber [
	"The part of the token that can be wrong, between 0 and 1."

	rate := (aNumber max: 0) min: 1
]

{ #category : 'private' }
CoToleranceBin >> scoreForCandidate: aCandidateString token: aTokenString caseSensitive: aBoolean [
	"Answer how far the start of aCandidateString is from aTokenString, between 0 (excluded) and 1, or nil when the candidate is not an approximate match: it begins with the token, it does not begin with the first character of the token, it is too far, or the tolerance does not apply.
	The first character is never an edit: a typo rarely hits the first letter, and allowing it brought names such as IdentityBag for Sde."

	| candidate token maxEdits distance |
	candidate := aCandidateString asString.
	token := aTokenString asString.
	aBoolean ifFalse: [
		candidate := candidate asLowercase.
		token := token asLowercase ].
	(self shouldTryFuzzyFor: token candidate: candidate) ifFalse: [ ^ nil ].
	candidate first = token first ifFalse: [ ^ nil ].
	(candidate beginsWith: token) ifTrue: [ ^ nil ].
	maxEdits := (rate * token size) floor.
	maxEdits <= 0 ifTrue: [ ^ nil ].
	"Only the start of the candidate counts: its untyped suffix is irrelevant. A prefix longer than token size + maxEdits cannot be closer."
	distance := self class
		            damerauLevenshteinPrefixDistanceOf: token
		            in: (candidate first: (token size + maxEdits min: candidate size))
		            maxDistance: maxEdits.
	(distance isNil or: [ distance isZero ]) ifTrue: [ ^ nil ].
	^ distance / token size
]

{ #category : 'private' }
CoToleranceBin >> scoreOf: anEntry for: aFilter [
	"Compare with the case sensitivity of the Code Completion settings, not with the one of aFilter: the result set builders may give a case-sensitive filter whatever the setting."

	^ self scoreForCandidate: anEntry contents token: aFilter completionString caseSensitive: NECPreferences caseSensitive
]

{ #category : 'private' }
CoToleranceBin >> shouldTryFuzzyFor: token candidate: candidate [

	enabled ifFalse: [ ^ false ].
	(token size < minimumTokenSize or: [ candidate isEmpty ]) ifTrue: [ ^ false ].
	"Keep keyword arity stable"
	^ (token occurrencesOf: $:) = (candidate occurrencesOf: $:)
]
