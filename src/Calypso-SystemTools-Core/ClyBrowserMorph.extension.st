Extension { #name : 'ClyBrowserMorph' }

{ #category : '*Calypso-SystemTools-Core' }
ClyBrowserMorph >> allowSilentlyRemoveMethods: methods whichHaveSenders: senders [

	| singleSender sendersCount |
	sendersCount := senders size.
	sendersCount = 0 ifTrue: [ ^true].
	methods size = 1 & (sendersCount = 1) ifFalse: [^false].

	singleSender := senders itemAt: 1.
	^singleSender == methods first
]

{ #category : '*Calypso-SystemTools-Core' }
ClyBrowserMorph >> confirmEmptySystemQuery: aQuery [

	| showResult result |

	result := aQuery execute.
	result isEmpty ifTrue: [ ^true ].

	showResult := self application confirm: 'There are '
		, result size asString, ' ', aQuery description, '. Show them?'.
	showResult ifTrue: [self spawnQueryBrowserOn: aQuery].
	^false
]

{ #category : '*Calypso-SystemTools-Core' }
ClyBrowserMorph >> confirmUnusedVariablesInDefiningClass: variables [

	| refQuery classScope |
	classScope := ClyBothMetaLevelClassScope
		              ofAll: (variables collect: [ :each | each definingClass ])
		              in: self navigationEnvironment.
	refQuery := ClyVariableReferencesQuery ofAny: variables from: classScope.

	^ self confirmEmptySystemQuery: refQuery
]

{ #category : '*Calypso-SystemTools-Core' }
ClyBrowserMorph >> decorateMethodEditor: aMethodEditor [
]

{ #category : '*Calypso-SystemTools-Core' }
ClyBrowserMorph >> isMethodSelected: aMethod [

	^self methodSelection includesActualObject: aMethod
]

{ #category : '*Calypso-SystemTools-Core' }
ClyBrowserMorph >> searchConfiguring: aBlock [
	"Open the search dialog that aBlock configures, see StBrowserSearchPresenter class>>#searchConfiguring:.
	The answer is for this browser, so the dialog closes with it. A browser in a tab also closes with the window of its group."

	^ StBrowserSearchPresenter searchConfiguring: [ :presenter :dialog |
		  self ownerChain select: [ :each | each isSystemWindow ] thenDo: [ :window |
			  window announcer weak when: WindowClosed send: #close to: dialog.
			  dialog whenClosedDo: [ window announcer unsubscribe: dialog ] ].
		  aBlock value: presenter value: dialog ]
]
