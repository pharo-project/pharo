Class {
	#name : 'CoBinnedResultSetToleranceTest',
	#superclass : 'CoBasicCompletionTest',
	#instVars : [
		'completion',
		'rate',
		'abbreviationMatching',
		'caseSensitive',
		'toleranceEnabled'
	],
	#category : 'HeuristicCompletion-Tests-Core',
	#package : 'HeuristicCompletion-Tests',
	#tag : 'Core'
}

{ #category : 'private' }
CoBinnedResultSetToleranceTest >> selectorResultSet [
	"As built by CoASTResultSetBuilder, the fetcher keeps a narrow history."

	systemNavigation selectors: #( portion printOn: ).
	^ CoBinnedResultSet fetcher: (CoGlobalSelectorFetcher new
		   systemNavigation: systemNavigation;
		   yourself) withoutRepetition withNarrowHistory
]

{ #category : 'running' }
CoBinnedResultSetToleranceTest >> setUp [

	super setUp.
	toleranceEnabled := CoToleranceBin enabled.
	CoToleranceBin enable.
	rate := CoToleranceBin rate.
	CoToleranceBin rate: CoToleranceBin defaultRate.
	abbreviationMatching := CoSubsequenceBin abbreviationMatchingEnabled.
	CoSubsequenceBin abbreviationMatchingEnabled: true.
	caseSensitive := NECPreferences caseSensitive.
	NECPreferences caseSensitive: true.
	systemNavigation := CoMockSystemNavigation new
		                    globals:
			                    { 'StPresenter'. 'SpPresenter'. 'SpAbstractWidgetPresenter'. 'SpMenuPresenter'. 'SpPresenterBuilder'.
			                    'Prsen'. 'Widget'. 'OpalCompiler' };
		                    yourself.
	completion := CoBinnedResultSet fetcher: (CoGlobalVariableFetcher new
		               completionClass: self completionClass;
		               systemNavigation: systemNavigation;
		               yourself)
]

{ #category : 'running' }
CoBinnedResultSetToleranceTest >> tearDown [

	CoToleranceBin enabled: toleranceEnabled.
	CoToleranceBin rate: rate.
	CoSubsequenceBin abbreviationMatchingEnabled: abbreviationMatching.
	NECPreferences caseSensitive: caseSensitive.
	super tearDown
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testAbbreviationMatches [
	"Entries containing the characters of the token in order are found, the camel-case ones first"

	completion filter: (CoBeginsWithFilter caseSensitive: true filterString: 'SPB').
	self
		assert: ((completion first: 20) collect: [ :e | e contents ] as: Array)
		equals: #( 'SpPresenterBuilder' 'SpAbstractWidgetPresenter' )
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testAbbreviationMatchesAfterNarrowing [
	"As built by CoASTResultSetBuilder, the fetcher keeps a narrow history"

	completion := CoBinnedResultSet fetcher: completion fetcher withoutRepetition withNarrowHistory.
	completion filter: (CoBeginsWithFilter caseSensitive: true filterString: 'SP').
	completion first: 20.
	completion replaceFilterWith: (CoBeginsWithFilter caseSensitive: true filterString: 'SPB').
	self
		assert: ((completion first: 20) collect: [ :e | e contents ] as: Array)
		equals: #( 'SpPresenterBuilder' 'SpAbstractWidgetPresenter' )
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testApproximateMatchesDoNotStopTheScanBeforeExactOnes [

	| names resultSet |
	names := ((1 to: 30) collect: [ :each | 'BlLa' , each printString ]) , #( 'BlLinearLayout' ).
	resultSet := CoBinnedResultSet fetcher:
		             (CoCollectionFetcher onCollection: (names collect: [ :each | CoGlobalEntry contents: each node: nil ])).
	resultSet filter: (CoCaseSensitiveBeginsWithFilter filterString: 'BlLi').

	self assert: ((resultSet first: 20) collect: [ :each | each contents ]) first equals: 'BlLinearLayout'
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testApproximateMatchesLimitStopsTheScan [

	| names resultSet |
	names := ((1 to: CoBinnedResultSet approximateMatchesLimit + 10) collect: [ :each | 'BlLa' , each printString ])
	         , #( 'BlLinearLayout' ).
	resultSet := CoBinnedResultSet fetcher:
		             (CoCollectionFetcher onCollection: (names collect: [ :each | CoGlobalEntry contents: each node: nil ])).
	resultSet filter: (CoCaseSensitiveBeginsWithFilter filterString: 'BlLi').
	resultSet fetch: 20.

	self assertEmpty: resultSet bins first results.
	self assert: resultSet approximateMatchesCount equals: CoBinnedResultSet approximateMatchesLimit
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testBinsHaveTheirOwnSettings [

	| filter entry disabled |
	filter := CoCaseSensitiveBeginsWithFilter filterString: 'drgee'.
	entry := CoSelectorEntry contents: 'degree' node: nil.
	disabled := CoToleranceBin new
		            enabled: false;
		            yourself.

	self deny: (disabled accepts: entry for: filter).
	self assert: (CoToleranceBin new accepts: entry for: filter)
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testChangingTheDefaultsKeepsTheSettingsOfABin [

	| tolerance subsequence |
	tolerance := CoToleranceBin new.
	subsequence := CoSubsequenceBin new.
	CoToleranceBin disable.
	CoToleranceBin rate: 0.1.
	CoSubsequenceBin abbreviationMatchingEnabled: false.

	self assert: tolerance enabled.
	self assert: tolerance rate equals: CoToleranceBin defaultRate.
	self assert: subsequence enabled
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testDisabledToleranceFindsNoTypo [

	completion bins: { (CoToleranceBin new
		 enabled: false;
		 yourself) }.
	completion filter: (CoBeginsWithFilter caseSensitive: true filterString: 'SpPresneter').

	self assertEmpty: (completion first: 20)
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testDisablingToleranceKeepsItsRate [

	CoToleranceBin rate: 0.3.
	CoToleranceBin disable.
	self deny: CoToleranceBin enabled.

	CoToleranceBin enable.
	self assert: CoToleranceBin enabled.
	self assert: CoToleranceBin rate equals: 0.3
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testExactAndFuzzyMatchesOrder [
	"Exact matches appear before approximate ones"

	| candidates |
	completion bins: {
		CoBeginsWithBin new.
		(CoToleranceBin new
			 rate: 0.3;
			 yourself) }.
	completion filter: (CoBeginsWithFilter caseSensitive: true filterString: 'SpPresenter').
	candidates := (completion fetch: 20) results.
	self assert: ((candidates first: 2) collect: [ :e | e contents ] as: Array) equals: #( 'SpPresenter' 'SpPresenterBuilder' )
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testFuzzyMatchesOrder [
	"Approximate matches are ordered from the closest"

	| candidates |
	completion bins: { (CoToleranceBin new
		 rate: 0.8;
		 yourself) }.
	completion filter: (CoBeginsWithFilter caseSensitive: true filterString: 'SpPreseny').
	candidates := (completion fetch: 20) results.
	self assert: ((candidates first: 2) collect: [ :e | e contents ] as: Array) equals: #( 'SpPresenter' 'SpPresenterBuilder' )
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testMissingLetterRanksBeforeFurtherMatches [

	| bin filter |
	bin := CoToleranceBin new.
	filter := CoCaseSensitiveBeginsWithFilter filterString: 'dgree'.
	#( dareToCompare deregisterSemaphore degrees ) do: [ :each | bin add: (CoSelectorEntry contents: each node: nil) for: filter ].
	self assert: (bin results collect: [ :each | each contents ] as: Array) equals: #( degrees dareToCompare deregisterSemaphore )
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSelectorTypoIsFoundWithoutAbbreviations [

	CoSubsequenceBin abbreviationMatchingEnabled: false.
	completion := self selectorResultSet.
	completion filter: (CoBeginsWithFilter caseSensitive: true filterString: 'porintOn:').

	self assert: ((completion first: 20) collect: [ :each | each contents ] as: Array) equals: #( printOn: )
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSelectorTypoIsFoundWithoutAbbreviationsWhileTyping [

	CoSubsequenceBin abbreviationMatchingEnabled: false.
	completion := self selectorResultSet.
	completion filter: (CoBeginsWithFilter caseSensitive: true filterString: 'por').
	self assert: ((completion first: 20) collect: [ :each | each contents ] as: Array) equals: #( portion ).
	completion replaceFilterWith: (CoBeginsWithFilter caseSensitive: true filterString: 'porintOn:').

	self assert: ((completion first: 20) collect: [ :each | each contents ] as: Array) equals: #( printOn: )
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSubsequenceDisabledBySetting [

	CoSubsequenceBin abbreviationMatchingEnabled: false.

	self deny: (CoSubsequenceBin new
		 accepts: (CoSelectorEntry contents: 'degree' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'dgr'))
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSubsequenceIgnoresOneCharacterTokens [

	self deny: (CoSubsequenceBin new
		 accepts: (CoGlobalEntry contents: 'OrderedCollection' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'C'))
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSubsequenceIsEnabledByDefault [
	"nil is the value of the setting before anyone changes it. tearDown restores the setting."

	CoSubsequenceBin abbreviationMatchingEnabled: nil.

	self assert: CoSubsequenceBin abbreviationMatchingEnabled
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSubsequenceMatchesFromThreeCharacters [

	self assert: (CoSubsequenceBin new
		 accepts: (CoSelectorEntry contents: 'degree' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'dgr'))
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSubsequenceMatchesTwoCharacterTokensOnWordStarts [

	self assert: (CoSubsequenceBin new
		 accepts: (CoGlobalEntry contents: 'OrderedCollection' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'OC'))
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSubsequenceRanksCamelCaseMatchesFirst [

	| bin filter |
	bin := CoSubsequenceBin new.
	filter := CoCaseSensitiveBeginsWithFilter filterString: 'Sde'.
	#( SDL_Event StDebugger ) do: [ :each | bin add: (CoGlobalEntry contents: each node: nil) for: filter ].
	self assert: (bin results collect: [ :each | each contents ] as: Array) equals: #( StDebugger SDL_Event )
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSubsequenceRejectsScatteredLetters [

	self deny: (CoSubsequenceBin new
		 accepts: (CoSelectorEntry contents: 'deregisterSemaphore' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'dgree'))
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testSubsequenceRejectsTwoCharacterTokensOutsideWordStarts [

	self deny: (CoSubsequenceBin new
		 accepts: (CoGlobalEntry contents: 'OCPragmaNode' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'Or'))
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testToleranceIgnoresCaseWhenSettingIsCaseInsensitive [

	NECPreferences caseSensitive: false.

	self assert: (CoToleranceBin new
		 accepts: (CoGlobalEntry contents: 'StDebugger' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'Sdeb'))
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testToleranceIsEnabledByDefault [
	"nil is the value before anyone changes it. tearDown restores it."

	CoToleranceBin enabled: nil.

	self assert: CoToleranceBin enabled
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testToleranceKeepsTheFirstLetter [

	NECPreferences caseSensitive: false.

	self deny: (CoToleranceBin new
		 accepts: (CoGlobalEntry contents: 'IdentityBag' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'Sde'))
]

{ #category : 'tests' }
CoBinnedResultSetToleranceTest >> testToleranceRespectsCaseWhenSettingIsCaseSensitive [

	NECPreferences caseSensitive: true.

	self deny: (CoToleranceBin new
		 accepts: (CoGlobalEntry contents: 'StDebugger' node: nil)
		 for: (CoCaseSensitiveBeginsWithFilter filterString: 'Sdeb'))
]
