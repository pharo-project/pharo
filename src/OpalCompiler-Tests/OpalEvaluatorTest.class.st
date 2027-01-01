Class {
	#name : 'OpalEvaluatorTest',
	#superclass : 'TestCase',
	#category : 'OpalCompiler-Tests-Misc',
	#package : 'OpalCompiler-Tests',
	#tag : 'Misc'
}

{ #category : 'tests' }
OpalEvaluatorTest >> testCompilationErrorDoesNotExecuteTheCode [

	| array |
	array := Array new: 1.
	OpalEvaluator new
		receiver: array;
		onCompilationError: [ :notice | nil ];
		evaluate: 'self at: 1 put: 42. 1 +'.
	self assert: array first isNil
]

{ #category : 'tests' }
OpalEvaluatorTest >> testCompilationErrorEvaluatesTheBlockWithTheNotice [

	| notice |
	notice := OpalEvaluator new
		          onCompilationError: [ :aNotice | aNotice ];
		          evaluate: '1 +'.
	self assert: notice isSyntaxError
]

{ #category : 'tests' }
OpalEvaluatorTest >> testCompilationErrorWithoutBlockSignalsAnError [

	self should: [ OpalEvaluator new evaluate: '1 +' ] raise: OCCodeError
]

{ #category : 'tests' }
OpalEvaluatorTest >> testErrorOfTheCodeCompiledByTheExecutionIsNotACompilationError [
	"The code compiles, but it compiles other code that does not"

	| failed evaluator |
	failed := false.
	evaluator := OpalEvaluator new onCompilationError: [ :notice | failed := true ].
	self should: [ evaluator evaluate: 'OpalEvaluator new evaluate: ''1 +''' ] raise: OCCodeError.
	self deny: failed
]

{ #category : 'tests' }
OpalEvaluatorTest >> testEvaluateOnAReceiver [

	self assert: (OpalEvaluator new receiver: 3 @ 4; evaluate: 'x + self y') equals: 7
]

{ #category : 'tests' }
OpalEvaluatorTest >> testEvaluateWithAnotherCompiler [

	| compiler |
	compiler := OpalCompiler new
		            bindings: { (#z -> 5) };
		            yourself.
	self
		assert: ((OpalEvaluator compiler: compiler)
				 receiver: 3 @ 4;
				 evaluate: 'x + z')
		equals: 8
]

{ #category : 'tests' }
OpalEvaluatorTest >> testExecutionErrorIsNotACompilationError [

	| failed evaluator |
	failed := false.
	evaluator := OpalEvaluator new onCompilationError: [ :notice | failed := true ].
	self should: [ evaluator evaluate: '1 / 0' ] raise: ZeroDivide.
	self deny: failed
]
