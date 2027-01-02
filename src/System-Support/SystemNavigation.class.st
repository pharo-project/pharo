"
I support the navigation of the system. 
I act as a facade but as I could require some state or different way of navigating the system all my behavior are on the instance side.
I should (it is not complety done yet) be parametrized by an environment (aSystemEnvironment) that scopes my queries.
"
Class {
	#name : 'SystemNavigation',
	#superclass : 'Object',
	#instVars : [
		'environment'
	],
	#classInstVars : [
		'navigationClass'
	],
	#category : 'System-Support-Image',
	#package : 'System-Support',
	#tag : 'Image'
}

{ #category : 'activation' }
SystemNavigation class >> activate [
	"hook if a subclass wants to know if it is handling navigation now"
]

{ #category : 'activation' }
SystemNavigation class >> deactivate [
	"Hook if a class needs to be notified if it is not the system's navigation class"
	
	
	
]

{ #category : 'accessing' }
SystemNavigation class >> default [
	^ self navigationClass new
]

{ #category : 'class initialization' }
SystemNavigation class >> initialize [

	navigationClass := SystemNavigation 
]

{ #category : 'accessing' }
SystemNavigation class >> navigationClass [

	^ navigationClass
]

{ #category : 'accessing' }
SystemNavigation class >> navigationClass: aClass [ 

	(navigationClass = aClass) ifTrue: [ ^ self ].
		
	navigationClass deactivate.

	navigationClass := aClass.
	
	navigationClass activate.
]

{ #category : 'settings' }
SystemNavigation class >> settingsOn: aBuilder [
<systemsettings>

	(aBuilder pickOne: #navigationClass)
		label: 'System Navigation Provider';
		description: 'Class used for IDE search (implementors, senders, classes, selectors)';
		target: self;
		getSelector: #navigationClass;
		setSelector: #navigationClass: ;
		defaultValue: SystemNavigation;
		domainValues: { SystemNavigation }, SystemNavigation allSubclasses;
		parentName: #codeBrowsing
	
]

{ #category : 'queries' }
SystemNavigation >> allBehaviors [
	^ self environment allBehaviors
]

{ #category : 'queries' }
SystemNavigation >> allBehaviorsDo: aBlock [
	"Execute a block on each class, metaclass, trait and trait class"

	self environment allBehaviorsDo: aBlock
]

{ #category : 'queries' }
SystemNavigation >> allCallsOn: aSymbol [
	"Answer a Collection of all the methods that call on the provided symbol even deeply embedded in literal array."
	"self new allCallsOn: #allCallsOn:"

	^ self allReferencesTo: aSymbol
]

{ #category : 'queries' }
SystemNavigation >> allClassNamesStartingWith: aString do: aBlock [

	self allClassNamesStartingWith: aString do: aBlock caseSensitive: true
]

{ #category : 'queries' }
SystemNavigation >> allClassNamesStartingWith: aString do: aBlock caseSensitive: cs [

	self allClassesDo: [ :e |
		(e name beginsWith: aString caseSensitive: cs)
			ifTrue: [ aBlock value: e name ] ]
]

{ #category : 'queries' }
SystemNavigation >> allClasses [
	"Returns all the classes in the current environment."

	^ self environment allClasses
]

{ #category : 'queries' }
SystemNavigation >> allClassesAndTraits [
	"Answer all the classes and traits present in the image. Note that metaclasses are not part of the answer"

	^ self environment allClassesAndTraits
]

{ #category : 'queries' }
SystemNavigation >> allClassesDo: aBlock [

	^ self environment allClassesDo: aBlock
]

{ #category : 'queries' }
SystemNavigation >> allClassesImplementing: aSelector [
	"Answer all classes that implement the message aSelector."
	^self allBehaviors select: [:class | class includesSelector: aSelector]
]

{ #category : 'queries' }
SystemNavigation >> allExistingProtocolsFor: instanceSide [
	"Answer all protocols on instance or class side"

	^ self allClasses flatCollectAsSet: [ :class |
		  instanceSide
			  ifTrue: [ class protocolNames ]
			  ifFalse: [ class class protocolNames ] ]
]

{ #category : 'queries' }
SystemNavigation >> allGlobalNamesDo: aBlock [

	self environment keysDo: [ :globalName | aBlock value: globalName ]
]

{ #category : 'queries' }
SystemNavigation >> allGlobalNamesStartingWith: aString do: aBlock caseSensitive: cs [

	self environment keysDo: [ :globalName | (globalName beginsWith: aString caseSensitive: cs) ifTrue: [ aBlock value: globalName ] ]
]

{ #category : 'private' }
SystemNavigation >> allGlobalRefsOn: aSymbol [
	"Answer all references to globals"
	"self new allGlobalRefsOn: #ActiveWorld"

	| binding|
	binding := self environment bindingOf: aSymbol.
	binding ifNil: [ ^ #() ].
	^ self allReferencesTo: binding
]

{ #category : 'queries' }
SystemNavigation >> allImplementedMessages [
	"Answer a Collection of all the messages that are implemented in the system."

	^Symbol selectorTable
]

{ #category : 'queries' }
SystemNavigation >> allImplementorsOf: aSelector [
	"Answer all the methods that implement the message aSelector."

	^ self allBehaviors
		select: [ :class | class includesSelector: aSelector ]
		thenCollect: [ :class | class >> aSelector ]
]

{ #category : 'queries' }
SystemNavigation >> allMethods [
	"all methods, including copies from Traits"
	^ self environment allMethods
]

{ #category : 'queries' }
SystemNavigation >> allMethodsSelect: aBlock [
	"Answer a SortedCollection of each method that, when used as the block  argument to aBlock, gives a true result."

	| aCollection |
	aCollection := OrderedCollection new.
	self allBehaviorsDo: [:class |
		class	methodsDo: [:m |
			(aBlock value: m) ifTrue: [aCollection add: m]]].
	^ aCollection
]

{ #category : 'queries' }
SystemNavigation >> allObjects [
	"Answer an Array of all objects in the system.  Fail if there isn't enough memory to instantiate the result."

	<primitive: 178>
	^ self primitiveFailed
]

{ #category : 'queries' }
SystemNavigation >> allObjectsDo: aBlock [
	"Evaluate the argument, aBlock, for each object in the system, excluding immediates such as SmallInteger and Character."

	self allObjectsOrNil
		ifNotNil: [ :allObjects| allObjects do: aBlock ]
		ifNil: [ self error:'Error allocating a big enough array for all objects' ]
]

{ #category : 'queries' }
SystemNavigation >> allObjectsOrNil [
	"Answer an Array of all objects in the system.  Fail if there isn't enough memory to instantiate the result and answer nil."

	<primitive: 178>
	^ nil
]

{ #category : 'queries' }
SystemNavigation >> allPrimitiveMethods [
	"Answer all the methods that are implemented by primitives."

	^self allMethods
		select: [ :method | method isPrimitive ]
		thenCollect: [ :method | method methodClass name , ' ' ,
			     method selector , ' ', method primitive printString ]
]

{ #category : 'queries' }
SystemNavigation >> allReferencesTo: aLiteral [
	"Answer all the methods that refer to aLiteral even deeply embedded in literal array."

	| specialIndex isSymbol |
	"for speed we compute the special selector index once, not once per class"
	specialIndex := Smalltalk specialSelectorIndexOrNil: aLiteral.
	isSymbol := aLiteral isSymbol.
	^ Array streamContents: [ :stream |
		  self allBehaviorsDo: [ :class |
			  | targetLiteral |
			  targetLiteral := isSymbol
				                   ifTrue: [ class package visibleSelectorForSymbol: aLiteral ]
				                   ifFalse: [ aLiteral ].
			  class methodsDo: [ :method |
				  (method hasSelector: targetLiteral specialSelectorIndex: specialIndex) ifTrue: [ stream nextPut: method ] ] ] ]
]

{ #category : 'queries' }
SystemNavigation >> allReferencesTo: aLiteral do: aBlock [
	"Perform aBlock on all the references to aLiteral. As Literal Variables can not be in arrays or pragmas, use the faster non-thoroug version for them"

	self allBehaviorsDo: [ :class |
		aLiteral isSymbol
			ifFalse: [ (class whichMethodsReferTo: aLiteral) do: aBlock ]
			ifTrue: [ (class thoroughWhichMethodsReferTo: aLiteral) do: aBlock ] ]
]

{ #category : 'queries' }
SystemNavigation >> allReferencesTo: aLiteral in: classes [
	"Answer all the methods that refer to aLiteral even deeply embedded in literal array."

	^ classes flatCollect: [ :class | class thoroughWhichMethodsReferTo: aLiteral]
]

{ #category : 'queries' }
SystemNavigation >> allReferencesToBinding: aVariablesBinding [
	"Answer all the methods that refer to aVariableBinding, do not go into nested Arrays"

	^ self allBehaviors flatCollect: [ :class | class whichMethodsReferTo: aVariablesBinding ]
]

{ #category : 'queries' }
SystemNavigation >> allSelectorsDo: aBlock [

	Symbol selectorTable do: [ :e |
		aBlock value: e]
]

{ #category : 'queries' }
SystemNavigation >> allSelectorsStartingWith: aString do: aBlock [

	Symbol selectorTable do: [ :e |
		(e asString beginsWith: aString)
			ifTrue: [ aBlock value: e  ] ]
]

{ #category : 'message sends' }
SystemNavigation >> allSendersOf: selector [
	^self allReferencesTo: selector
]

{ #category : 'queries' }
SystemNavigation >> allSentButNotImplementedSelectors [

	"Answer all methods where a message is sent but the selector is not implemented anywhere in the system."

	^ self allMethods select: [ :method |
		  | ignored |
		  ignored := method allIgnoredNotImplementedSelectors.

		  method messages anySatisfy: [ :m |
			  m isUsedAsSelectorSymbol not 
					and: [ (ignored includes: m) not ] ] ]
]

{ #category : 'queries' }
SystemNavigation >> allSentMessages [
	"Answer the set of selectors which are sent somewhere in the system."
	| sent |
	sent := IdentitySet new.
	self allBehaviorsDo: [:each |
				each selectors
					do: [:sel | "Include all sels, but not if sent by self"
						(each compiledMethodAt: sel) literalsDo: [:m |
								(m isSymbol) ifTrue: ["might be sent"
										m == sel ifFalse: [sent add: m]].
								(m isMemberOf: Array) ifTrue: ["might be performed"
										m do: [:x | (x isSymbol) ifTrue: [x == sel ifFalse: [sent add: x]]]]]]].
		"The following may be sent without being in any literal frame"
		1
			to: Smalltalk specialSelectorSize
			do: [:index | sent
					add: (Smalltalk specialSelectorAt: index)].
	^ sent
]

{ #category : 'package scoping' }
SystemNavigation >> allSentMessagesInClass: aClass [
	"Answer the set of selectors which are sent somewhere in the system."
	| sent |
	sent := IdentitySet new.
	self allSentMessagesInClass: aClass do: [ :e | sent add: e ].
	^ sent
]

{ #category : 'package' }
SystemNavigation >> allSentMessagesInClass: aClass do: aBlock [
	"Answer the set of selectors which are sent somewhere in the system."
	aClass methodsDo: [:method | "Include all sels, but not if sent by self"
		method literalsDo: [:literal |
			(literal isSymbol) ifTrue: ["might be sent"
				literal == method selector ifFalse: [ aBlock value: literal ]].
			(literal isMemberOf: Array) ifTrue: ["might be performed"
				literal do: [:x | (x isSymbol) ifTrue: [ x == method selector ifFalse: [ aBlock value: x ]]]]]].
	"The following may be sent without being in any literal frame"
	1
		to: Smalltalk specialSelectorSize
		do: [:index | aBlock value: (Smalltalk specialSelectorAt: index)]
]

{ #category : 'package scoping' }
SystemNavigation >> allSentMessagesInPackage: aPackage [
	| sent |
	sent := IdentitySet new.
	self allSentMessagesInPackage: aPackage do: [ :e | sent add: e ].
	^ sent
]

{ #category : 'package scoping' }
SystemNavigation >> allSentMessagesInPackage: aPackage do: aBlock [
	"Answer the set of selectors which are sent somewhere in the system."

	aPackage definedClasses do: [ :class | self allSentMessagesInClass: class do: aBlock ]
]

{ #category : 'queries' }
SystemNavigation >> allSymbolsDo: aBlock [

	Symbol allSymbolTablesDo: [ :e |
		aBlock value: e  ]
]

{ #category : 'queries' }
SystemNavigation >> allSymbolsStartingWith: aString do: aBlock [

	Symbol allSymbolTablesDo: [ :e |
		(e beginsWith: aString)
			ifTrue: [ aBlock value: e  ] ]
]

{ #category : 'queries' }
SystemNavigation >> allUnsentMessagesIn: selectorSet [
	"Answer the subset of selectorSet which are not sent anywhere in the system. As allSentMessages does not recurse into nested Arrays, filter with #allCallsOn, which does"

	^ (selectorSet copyWithoutAll: self allSentMessages)
			select: [ :each | (self allCallsOn: each) isEmpty ]
]

{ #category : 'accessing' }
SystemNavigation >> environment [
	^ environment
]

{ #category : 'accessing' }
SystemNavigation >> environment: aSystemEnvironment [

	environment := aSystemEnvironment
]

{ #category : 'private' }
SystemNavigation >> headingAndAutoselectForLiteral: aLiteral do: binaryBlock [
	"Evaluate aBlock with either Users of ... or Senders of ... plus the auto-select string for the given literal.  aLiteral can be a Symbol, a VariableBinding or an arbitrary object."

	| autoSelect |
	^ aLiteral isSymbol
		ifTrue: [ binaryBlock value: 'Senders of ', aLiteral value: aLiteral ]
		ifFalse:
			[ autoSelect := aLiteral isVariableBinding
							ifTrue: [ aLiteral key ]
							ifFalse: [ aLiteral printString ].
			binaryBlock value: 'Users of ', autoSelect value: autoSelect ]
]

{ #category : 'initialization' }
SystemNavigation >> initialize [

	super initialize.
	self environment: Smalltalk globals
]

{ #category : 'queries' }
SystemNavigation >> instanceSideMethodsWithNilKeyInLastLiteral [
	"This answers all the instance side methods that has NIL as the key in their last literal. There should be none (only class side methods have this)"

	^ self
		allMethodsSelect: [ :each |
			(((each literalAt: each numLiterals) key isNil
					and: [ (each literalAt: each numLiterals) value isMeta not ])
						and: [ each methodClass ~= UndefinedObject ]) and: [ each isInstalled ] ]
]

{ #category : 'message sends' }
SystemNavigation >> isUnsentMessage: selector [
	^ self allBehaviors
		noneSatisfy: [ :behavior | behavior thoroughHasSelectorReferringTo: selector ]
]

{ #category : 'queries' }
SystemNavigation >> methods [
	"all methods, but without those installed by Traits"
	^ self environment methods
]

{ #category : 'identifying obsoletes' }
SystemNavigation >> methodsReferencingObsoleteClasses [
	"Returns all methods that reference obsolete behaviors"

	| obsClasses |
	obsClasses := self obsoleteClasses.

	^Array streamContents: [ :methods |
		obsClasses keysAndValuesDo:
			[ :index :each | | obsRefs |
			obsRefs := each pointersToExcept: obsClasses.
			obsRefs do: [ :ref |
				"Figure out if it may be a global"
				(ref isVariableBinding and: [ref key isString	"or Symbol"])
					ifTrue: [
						(ref pointersTo) do: [ :meth |
							meth isCompiledMethod
								ifTrue: [methods nextPut: meth]]]]]]
]

{ #category : 'identifying obsoletes' }
SystemNavigation >> obsoleteClasses [
	"SystemNavigation new obsoleteClasses inspect"
	"NOTE:  Also try inspecting comments below"

	| obs |
	obs := OrderedCollection new.
	Smalltalk garbageCollect.
	Metaclass
		allInstancesDo: [ :m |
			| c |
			c := m soleInstance.
			(c isNotNil and: [ c isObsolete ])
				ifTrue: [ obs add: c ] ].
	^ obs asArray

"Likely in a ClassDict or Pool...
(Association allInstances select: [:a | (a value isKindOf: Class) and: [a value isObsolete]]) asArray
"

"Obsolete class refs or super pointer in last lit of a method...
| n l found |
SystemNavigation new browseAllSelect:
	[:m | found := false.
	1 to: m numLiterals do:
		[:i | (((l := m literalAt: i) isMemberOf: Association)
				and: [(l value isKindOf: Behavior)
				and: [l value isObsolete]])
			ifTrue: [found := true]].
	found]
"
]

{ #category : 'removing' }
SystemNavigation >> removeClass: aClass [
	"Remove the selected class from the system, at interactive user request.  Make certain the user really wants to do this, since it is not reversible.  Answer true if removal actually happened."

	| message className classToRemove result |
	aClass ifNil: [ ^ false ].
	classToRemove := aClass instanceSide.
	className := classToRemove name.
	message := self removeClassMessageFor: className.
	(result := ConfirmationRequest signal: message) ifTrue: [
			classToRemove subclasses ifNotEmpty: [ (ConfirmationRequest signal: 'Class has subclasses: ' , message) ifFalse: [ ^ false ] ].
			classToRemove removeFromSystem ].
	^ result
]

{ #category : 'removing' }
SystemNavigation >> removeClassMessageFor: className [
	^ 'Are you certain that you
want to REMOVE the class ' , className
		,
			'
from the system?'
]

{ #category : 'removing' }
SystemNavigation >> removeMethod: aCompiledMethod inClass: aClass [
	"If a message is selected, create a Confirmer so the user can verify that
	the currently selected message should be removed from the system. If
	so, remove it. "
	| messageName |

	aCompiledMethod ifNil: [ ^ false ].
	messageName := aCompiledMethod selector.
	(aClass includesLocalSelector: messageName)
		ifTrue: [ aClass removeSelector: messageName ].

	^ true
]
