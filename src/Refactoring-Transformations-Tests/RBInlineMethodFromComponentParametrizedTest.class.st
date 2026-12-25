Class {
	#name : 'RBInlineMethodFromComponentParametrizedTest',
	#superclass : 'RBAbstractRefactoringTest',
	#category : 'Refactoring-Transformations-Tests-SingleParametrized',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'SingleParametrized'
}

{ #category : 'building suites' }
RBInlineMethodFromComponentParametrizedTest class >> testParameters [
	^ ParametrizedTestMatrix new
		addCase: { #rbClass -> RBInlineMethodFromComponentRefactoring };
		yourself
]

{ #category : 'accessing' }
RBInlineMethodFromComponentParametrizedTest >> constructor [
	^ #inline:inMethod:forClass:
]

{ #category : 'tests - failures' }
RBInlineMethodFromComponentParametrizedTest >> testFailureInlineMethodFromComponentFailure [

	self shouldFail: (self createRefactoringWithArguments: {
				 (50 to: 64).
				 #inlineFailed.
				 RBClassDataForRefactoringTest })
]

{ #category : 'tests' }
RBInlineMethodFromComponentParametrizedTest >> testInlineComponentIntoCascadedMessage [
	| refactoring |
	self proceedThroughWarning:
		[ refactoring := self createRefactoringWithModel: (self modelOnTestClassesAnd: { Behavior }) andArguments:
				{(95 to: 139) . #inlineComponent . RBClassDataForRefactoringTest}.
		refactoring classOfTheMethodToInline: (refactoring model classNamed: #Behavior).
		(refactoring model classNamed: #Behavior)
			compile: 'hasImmediateInstances ^self format = 0'
			classified: #(#accessing ).
		self
			setupInlineExpressionFor: refactoring
			toReturn: false.
		self executeRefactoring: refactoring ].
	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest)
		parseTreeForSelector: #inlineComponent)
		equals: (self parseMethod: 'inlineComponent
		
	<ignoreNotImplementedSelectors: #(hasImmediateInstances)>
	| a aBehavior |
	a := 5.
	aBehavior := a class.
	aBehavior superclass.
	aBehavior format = 0.
	^aBehavior yourself')
]

{ #category : 'tests' }
RBInlineMethodFromComponentParametrizedTest >> testInlineComponentMethodMax [
	| refactoring |
	self proceedThroughWarning: [ | class |
			
			refactoring := self createRefactoringWithModel: (self modelOnTestClassesAnd: { Magnitude }) andArguments:
				{ (47 to: 58) . #inlineMax . RBClassDataForRefactoringTest }.
			class := refactoring model classNamed: #Magnitude.
			refactoring classOfTheMethodToInline: class.
			self flag: #todo. "Should be removed when inline will create extra binding when
								  the expression is used multiple times."
			self setupInlineExpressionFor: refactoring toReturn: false.
			
			class
				compile:
					'max: aMagnitude
					"Answer the receiver or the argument, whichever has the greater magnitude."

					self > aMagnitude
						ifTrue: [^self]
						ifFalse: [^aMagnitude]'

			classified: #(#accessing ).
		self
			setupImplementorToInlineFor: refactoring
			toReturn: class.
	
		self executeRefactoring: refactoring ].
	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest) parseTreeForSelector: #inlineMax) equals: (self parseMethod: 'inlineMax
				| x y q aMagnitude1 |
				x := 5.
				y := 10.
				aMagnitude1 := x + 1.
				q := aMagnitude1 > y
				ifTrue: [ aMagnitude1 ]
				ifFalse: [ y ].
				^ q')
]

{ #category : 'tests' }
RBInlineMethodFromComponentParametrizedTest >> testInlineEmptyComponentMethod [
	| refactoring |

	self proceedThroughWarning:
		[ refactoring := self createRefactoringWithArguments:
			 { (95 to: 151) . #inlineComponent . RBClassDataForRefactoringTest }.
			refactoring classOfTheMethodToInline: (refactoring model classNamed: #Object).
		self
			setupInlineExpressionFor: refactoring
			toReturn: false.
		"The following line is needed because some people implement #yourself themselves."
		self
			setupImplementorToInlineFor: refactoring
			toReturn: (refactoring model classNamed: #Object).
		self executeRefactoring: refactoring ].
	self assert: ((refactoring model classNamed: #RBClassDataForRefactoringTest)
		parseTreeForSelector: #inlineComponent)
		equals: (self parseMethod: 'inlineComponent
	<ignoreNotImplementedSelectors: #(hasImmediateInstances)>
	| a anObject |
	a := 5.
	anObject := a class.
	anObject superclass.
	anObject hasImmediateInstances.
	^anObject')
]

{ #category : 'tests' }
RBInlineMethodFromComponentParametrizedTest >> testModelInlineMethodWithSameVariableNames [
	| class refactoring |
	model := RBNamespace new.
	class := model classNamed: self class name.
	class compile: 'a9: a b9: b ^self + a + b' classified: #(#accessing).
	(model classNamed: #Object)
		compile: 'foo | a b c | a := InlineMethodFromComponentTest new. b := 1. c := 2. ^a a9: b b9: c'
		classified: #(#accessing).
	self proceedThroughWarning:
			[refactoring := self createRefactoringWithModel: model andArguments:
				{ (72 to: 84) . #foo . (model classNamed: #Object)}.
			refactoring classOfTheMethodToInline: class.
			self setupInlineExpressionFor: refactoring toReturn: false.
			self executeRefactoring: refactoring].
	self assert: ((refactoring model classNamed: #Object) parseTreeForSelector: #foo)
			equals: (self
						parseMethod: 'foo | a b c | a := InlineMethodFromComponentTest new. b := 1. c := 2. ^a + b + c')
]

{ #category : 'tests' }
RBInlineMethodFromComponentParametrizedTest >> testModelInlineMethodWithSameVariableNames1 [
	| class refactoring |
	model := RBNamespace new.
	class := model classNamed: #Rectangle.
	class
		compile: 'rectangleRelativeTo: aRectangle ^self origin extent: aRectangle extent'
		classified: #(#accessing).
	(model classNamed: #Object)
		compile: 'foo | aRectangle temp | aRectangle := 0@0 corner: 1@1. temp := aRectangle. ^aRectangle rectangleRelativeTo: temp'
		classified: #(#accessing).
	self proceedThroughWarning:
			[refactoring := self createRefactoringWithModel: model andArguments:
				 { (77 to: 112) . #foo . (model classNamed: #Object)}.
			refactoring classOfTheMethodToInline: class.
			self setupInlineExpressionFor: refactoring toReturn: false.
			self setupImplementorToInlineFor: refactoring toReturn: class.
			self executeRefactoring: refactoring].
	self assert: ((refactoring model classNamed: #Object) parseTreeForSelector: #foo)
			equals: (self
						parseMethod: 'foo | aRectangle temp | aRectangle := 0@0 corner: 1@1. temp := aRectangle. ^aRectangle origin extent: temp extent')
]

{ #category : 'tests' }
RBInlineMethodFromComponentParametrizedTest >> testModelInlineMethodWithSameVariableNames2 [
	| class refactoring |
	model := RBNamespace new.
	class := model classNamed: self class name.
	class compile: 'a9: a b9: b ^self + a + b' classified: #(#accessing).
	(model classNamed: #Object)
		compile: 'foo | a b c | a := InlineMethodFromComponentTest new. b := 1. c := 2. ^c a9: b b9: a'
		classified: #(#accessing).
	self proceedThroughWarning:
			[refactoring := self createRefactoringWithModel: model andArguments:
				{ (72 to: 84) . #foo . (model classNamed: #Object) }.
				refactoring classOfTheMethodToInline: class.
			self setupInlineExpressionFor: refactoring toReturn: false.
			self executeRefactoring: refactoring].
	self assert: ((refactoring model classNamed: #Object) parseTreeForSelector: #foo)
				equals: (self
						parseMethod: 'foo | a b c | a := InlineMethodFromComponentTest new. b := 1. c := 2. ^c + b + a')
]
