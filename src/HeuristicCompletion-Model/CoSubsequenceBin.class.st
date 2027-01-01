"
I am the bin of the abbreviations of entries: an entry belongs to me when it starts with the first character of the completion token and contains the other characters of the token in the same order, whatever their case, such as `SpPresenterBuilder` for `SPB` or `degree` for `dgr`. I score each entry and keep my entries from the best score, so `StDebugger` comes before `SDL_Event` for `Sde`. I come after the begins-with bin and before the tolerance bin in a `CoBinnedResultSet`. See `CoResultBin` for my life cycle.

## Examples

```
CoSubsequenceBin instanceOnMistypedDegree
```

## Design Rationale

- The score rewards what a person means by an abbreviation: characters at the start of words (camel-case humps, after an underscore or a digit), consecutive characters, and the same case; it penalises gaps and, slightly, the characters left after the last match. See `CoSubsequenceBin class>>letterScoreAt:in:for:after:`.
- I keep the best placement of the characters (dynamic programming), not the first one found: for `BlL`, the `L` of `Linear` in `BlLinearLayout` beats the `l` of `Element`.
- I accept an entry only when its score reaches half the score of a name beginning with the token (`CoSubsequenceBin class>>thresholdFor:`), so scattered letters (`deregisterSemaphore` for `dgree`) are left out.
- The first character must match, so that a few typed letters do not bring every name of the system that happens to contain them.
- I come before the tolerance bin: an abbreviation is a stronger hint than a typo, and the edit distance is too loose on short tokens.
- Tokens shorter than `CoSubsequenceBin class>>minimumTokenSize` (2) are left to the begins-with bin. Tokens shorter than `CoSubsequenceBin class>>wordStartsOnlyTokenSize` (3) match the starts of words only (`OrderedCollection` for `OC`): a free subsequence of 2 characters matches almost every name beginning with the same letter.

## Usage

The setting *Code Completion > Abbreviation matching* is the default of my instances; it is on (`CoSubsequenceBin abbreviationMatchingEnabled:`). It applies to the bins created after it changes; `enabled:` changes one bin. When I am off, I accept no entry.

## Implementation Notes

- Scoring a name costs a few microseconds; the scores of my entries are kept by `CoResultBin>>insert:score:before:`, so adding an entry does not sort the others again.
"
Class {
	#name : 'CoSubsequenceBin',
	#superclass : 'CoResultBin',
	#instVars : [
		'enabled'
	],
	#classVars : [
		'AbbreviationMatchingEnabled'
	],
	#category : 'HeuristicCompletion-Model-Core',
	#package : 'HeuristicCompletion-Model',
	#tag : 'Core'
}

{ #category : 'settings' }
CoSubsequenceBin class >> abbreviationMatchingEnabled [

	^ AbbreviationMatchingEnabled ifNil: [ AbbreviationMatchingEnabled := true ]
]

{ #category : 'settings' }
CoSubsequenceBin class >> abbreviationMatchingEnabled: aBoolean [

	AbbreviationMatchingEnabled := aBoolean
]

{ #category : 'instances' }
CoSubsequenceBin class >> instanceOnMistypedDegree [

	<sampleInstance>
	| bin |
	bin := self new.
	self addDemoEntriesTo: bin.
	^ bin
]

{ #category : 'scoring' }
CoSubsequenceBin class >> is: aTokenString wordStartsOf: aCandidateString [
	"Answer whether each character of aTokenString, case ignored, matches in order a character of aCandidateString that starts a word (OC for OrderedCollection)."

	| index |
	index := 0.
	aTokenString do: [ :character |
		index := (index + 1 to: aCandidateString size)
			         detect: [ :i |
			         (aCandidateString at: i) asLowercase = character asLowercase and: [ self isWordStartAt: i in: aCandidateString ] ]
			         ifNone: [ ^ false ] ].
	^ true
]

{ #category : 'scoring' }
CoSubsequenceBin class >> isWordStartAt: anIndex in: aString [
	"Answer whether the character at anIndex starts a word of aString: its first character, a camel-case hump (an uppercase letter after a lowercase one), or a letter after an underscore or a digit."

	| previous |
	anIndex = 1 ifTrue: [ ^ true ].
	previous := aString at: anIndex - 1.
	^ ((aString at: anIndex) isUppercase and: [ previous isLowercase ]) or: [
		  (previous = $_ or: [ previous isDigit ]) and: [ (aString at: anIndex) isLetter ] ]
]

{ #category : 'scoring' }
CoSubsequenceBin class >> letterScoreAt: anIndex in: aCandidate for: aCharacter after: aPreviousIndex [
	"Answer the score of matching aCharacter of the token on the character of aCandidate at anIndex, the previous character of the token being matched at aPreviousIndex.
	A letter is worth 1, plus 1 when its case is the same. Starting a word is worth 8, and 3 more when the previous letter also started a word (S-D of StDebugger for SDe). Following the previous letter directly is worth 6; each skipped character costs 1, at most 5 per gap."

	| score wordStart |
	score := 1.
	(aCandidate at: anIndex) = aCharacter ifTrue: [ score := score + 1 ].
	wordStart := self isWordStartAt: anIndex in: aCandidate.
	wordStart ifTrue: [
		score := score + 8.
		(self isWordStartAt: aPreviousIndex in: aCandidate) ifTrue: [ score := score + 3 ] ].
	^ anIndex = (aPreviousIndex + 1)
		  ifTrue: [ score + 6 ]
		  ifFalse: [ score - (anIndex - aPreviousIndex - 1 min: 5) ]
]

{ #category : 'accessing' }
CoSubsequenceBin class >> minimumTokenSize [
	"Answer the shortest token for which I accept entries.
	2, but tokens shorter than wordStartsOnlyTokenSize must match the starts of words only (OC for OrderedCollection): a free subsequence of 2 characters matches almost anything starting with the same letter (for Or, 394 of the 527 globals starting with O contain an r), filling the menu before the fetcher reaches the begins-with matches."

	^ 2
]

{ #category : 'scoring' }
CoSubsequenceBin class >> scoreForCandidate: aCandidateString token: aTokenString [
	"Answer how well aCandidateString matches aTokenString as an abbreviation, the higher the better, or nil when it does not: the first characters differ, or the other characters of the token are not all in aCandidateString, in the same order. Case is ignored to match, and rewarded when equal.
	I first reject candidates not containing the token in order (includesInOrder:caseSensitive:), then keep the best placement of the token characters (dynamic programming over the candidate positions), see letterScoreAt:in:for:after:. Each character left after the last match costs 0.1, so shorter names come first."

	| token candidate scores best |
	token := aTokenString asString.
	candidate := aCandidateString asString.
	(token isEmpty or: [ candidate isEmpty or: [ candidate first asLowercase ~= token first asLowercase ] ]) ifTrue: [ ^ nil ].
	"Cheap rejection before the dynamic programming: most candidates do not contain the token in order"
	(candidate includesInOrder: token caseSensitive: false) ifFalse: [ ^ nil ].
	"scores at: j is the best score of the token characters matched so far, the last one at position j"
	scores := Array new: candidate size.
	scores at: 1 put: 11 + (candidate first = token first
		 ifTrue: [ 1 ]
		 ifFalse: [ 0 ]).
	2 to: token size do: [ :i |
		| character next |
		character := token at: i.
		next := Array new: candidate size.
		i to: candidate size do: [ :j |
			(candidate at: j) asLowercase = character asLowercase ifTrue: [
				i - 1 to: j - 1 do: [ :k |
					(scores at: k) ifNotNil: [ :previous |
						| value |
						value := previous + (self
							          letterScoreAt: j
							          in: candidate
							          for: character
							          after: k).
						((next at: j) isNil or: [ value > (next at: j) ]) ifTrue: [ next at: j put: value ] ] ] ] ].
		scores := next ].
	best := nil.
	scores doWithIndex: [ :value :j |
		value ifNotNil: [
			| final |
			final := value - (candidate size - j / 10).
			(best isNil or: [ final > best ]) ifTrue: [ best := final ] ] ].
	^ best
]

{ #category : 'settings' }
CoSubsequenceBin class >> settingsOn: aBuilder [
	"Add to the Code Completion settings a switch for abbreviation matching (SPB for SpPresenterBuilder)."

	<systemsettings>
	(aBuilder setting: #abbreviationMatchingEnabled)
		parentName: #'Code Completion';
		target: self;
		defaultValue: true;
		label: 'Abbreviation matching';
		description:
			'Also propose entries whose letters contain the typed token in order, starting with the same letter, such as SpPresenterBuilder for SPB or degree for dgr. With 2 typed characters, only the starts of words count, such as OrderedCollection for OC.'
]

{ #category : 'scoring' }
CoSubsequenceBin class >> thresholdFor: aTokenString [
	"Answer the lowest score I accept for aTokenString: half the score of a candidate that begins with it, case aside (12 for the first character, 8 for each following one).
	Below it the characters are scattered in the candidate (deregisterSemaphore for dgree, doNotIgnore for dgre)."

	^ 12 + (8 * (aTokenString size - 1)) / 2
]

{ #category : 'accessing' }
CoSubsequenceBin class >> wordStartsOnlyTokenSize [
	"Answer the size from which a token may match characters that do not start a word."

	^ 3
]

{ #category : 'testing' }
CoSubsequenceBin >> accepts: anEntry for: aFilter [

	^ (self scoreOf: anEntry for: aFilter) isNotNil
]

{ #category : 'adding' }
CoSubsequenceBin >> add: anEntry for: aFilter [
	"Keep the entries ordered from the best abbreviation score, then alphabetically."

	self insert: anEntry score: (self scoreOf: anEntry for: aFilter) before: [ :score :other | score > other ]
]

{ #category : 'accessing' }
CoSubsequenceBin >> enabled [

	^ enabled
]

{ #category : 'accessing' }
CoSubsequenceBin >> enabled: aBoolean [

	enabled := aBoolean
]

{ #category : 'initialization' }
CoSubsequenceBin >> initialize [

	super initialize.
	enabled := self class abbreviationMatchingEnabled
]

{ #category : 'testing' }
CoSubsequenceBin >> matchesBeyondPrefix [

	^ enabled
]

{ #category : 'private' }
CoSubsequenceBin >> scoreOf: anEntry for: aFilter [
	"Answer the abbreviation score of anEntry for the token of aFilter, or nil when I do not accept it."

	| token score |
	enabled ifFalse: [ ^ nil ].
	token := aFilter completionString asString.
	token size < self class minimumTokenSize ifTrue: [ ^ nil ].
	(token size < self class wordStartsOnlyTokenSize and: [ (self class is: token wordStartsOf: anEntry contents asString) not ])
		ifTrue: [ ^ nil ].
	score := self class scoreForCandidate: anEntry contents token: token.
	^ (score isNotNil and: [ score >= (self class thresholdFor: token) ]) ifTrue: [ score ]
]
