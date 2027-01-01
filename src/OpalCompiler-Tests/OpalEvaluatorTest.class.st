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
		onCompilationError: [ nil ];
		evaluate: 'self at: 1 put: 42. 1 +'.
	self assert: array first isNil
]

{ #category : 'tests' }
OpalEvaluatorTest >> testCompilationErrorHasAllTheNotices [

	| error |
	error := OpalEvaluator new
		         onCompilationError: [ :anError | anError ];
		         evaluate: '| unused | NotAClass new. NotAnotherClass new'.
	self
		assert: (error errorNotices collect: [ :notice | notice node name ]) asArray
		equals: #( 'NotAClass' 'NotAnotherClass' ).
	self assert: error notices size equals: 3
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
	evaluator := OpalEvaluator new onCompilationError: [ :error | failed := true ].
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
	evaluator := OpalEvaluator new onCompilationError: [ :error | failed := true ].
	self should: [ evaluator evaluate: '1 / 0' ] raise: ZeroDivide.
	self deny: failed
]
