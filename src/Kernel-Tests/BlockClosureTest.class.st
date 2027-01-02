"
SUnit tests for BlockClosure
"
Class {
	#name : 'BlockClosureTest',
	#superclass : 'TestCase',
	#instVars : [
		'aBlock',
		'contextOfaBlock'
	],
	#category : 'Kernel-Tests-Methods',
	#package : 'Kernel-Tests',
	#tag : 'Methods'
}

{ #category : 'helpers' }
BlockClosureTest >> blockWithNonLocalReturn: resultObject [

	^[ ^resultObject ]
]

{ #category : 'running' }
BlockClosureTest >> setUp [
	super setUp.
	"we reference self to force a full block"
	aBlock := [self . 100@100 corner: 200@200].
	contextOfaBlock := thisContext
]

{ #category : 'tests' }
BlockClosureTest >> testCannotReturn [

	| block p semaphore |
	semaphore := Semaphore new.
	p := [ 
		block := self blockWithNonLocalReturn: #result.
		semaphore signal ] fork.
	semaphore wait.

	self should: [ block value ] raise: BlockCannotReturn withExceptionDo: [ :err |
		self assert: err result equals: #result.
		self assert: err home equals: block home ]
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testCull [
	"cull: evaluates the block with the argument if it takes one, else without it.
	Constant blocks implement it themselves, clean and full blocks use BlockClosure>>#cull:.
	Each block checks its class, so that all three kinds stay covered."
	| offset block |
	offset := 10.

	"Constant blocks: they only answer a literal"
	block := [  ].
	self assert: block class equals: ConstantBlockClosure.
	self assert: (block cull: 1) isNil.
	block := [ 0 ].
	self assert: block class equals: ConstantBlockClosure.
	self assert: (block cull: 1) equals: 0.
	block := [ :x | 0 ].
	self assert: block class equals: ConstantBlockClosure1Arg.
	self assert: (block cull: 1) equals: 0.
	block := [ :x :y | 0 ].
	self assert: block class equals: ConstantBlockClosure2Arg.
	self should: [ block cull: 1 ] raise: ArgumentsCountMismatch.
	block := [ :x :y :z | 0 ].
	self assert: block class equals: ConstantBlockClosure3Arg.
	self should: [ block cull: 1 ] raise: ArgumentsCountMismatch.

	"Clean blocks: no reference to self, instance variables or outer temporaries"
	block := [ 1 + 2 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1) equals: 3.
	block := [ :x | x + 2 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1) equals: 3.
	block := [ :x :y | x + y ].
	self assert: block class equals: CleanBlockClosure.
	self should: [ block cull: 1 ] raise: ArgumentsCountMismatch.
	"a constant block with more than 3 arguments is compiled as a clean block"
	block := [ :x :y :z :a | 0 ].
	self assert: block class equals: CleanBlockClosure.
	self should: [ block cull: 1 ] raise: ArgumentsCountMismatch.

	"Full blocks: they read the outer temporary offset"
	block := [ offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1) equals: 10.
	block := [ :x | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1) equals: 11.
	block := [ :x :y | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self should: [ block cull: 1 ] raise: ArgumentsCountMismatch.
	block := [ :x :y :z :a :b | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self should: [ block cull: 1 ] raise: ArgumentsCountMismatch
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testCullCull [
	"cull:cull: evaluates the block with as many of the two arguments as it takes.
	Constant blocks implement it themselves, clean and full blocks use BlockClosure>>#cull:cull:.
	Each block checks its class, so that all three kinds stay covered."
	<compilerOptions: #(+ optionCleanBlockClosure)>
	| offset block |
	offset := 10.

	"Constant blocks: they only answer a literal"
	block := [  ].
	self assert: block class equals: ConstantBlockClosure.
	self assert: (block cull: 1 cull: 2) isNil.
	block := [ 0 ].
	self assert: block class equals: ConstantBlockClosure.
	self assert: (block cull: 1 cull: 2) equals: 0.
	block := [ :x | 0 ].
	self assert: block class equals: ConstantBlockClosure1Arg.
	self assert: (block cull: 1 cull: 2) equals: 0.
	block := [ :x :y | 0 ].
	self assert: block class equals: ConstantBlockClosure2Arg.
	self assert: (block cull: 1 cull: 2) equals: 0.
	block := [ :x :y :z | 0 ].
	self assert: block class equals: ConstantBlockClosure3Arg.
	self should: [ block cull: 1 cull: 2 ] raise: ArgumentsCountMismatch.

	"Clean blocks: no reference to self, instance variables or outer temporaries"
	block := [ 1 + 2 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2) equals: 3.
	block := [ :x | x + 2 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2) equals: 3.
	block := [ :x :y | x + y ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2) equals: 3.
	block := [ :x :y :z | x + y + z ].
	self assert: block class equals: CleanBlockClosure.
	self should: [ block cull: 1 cull: 2 ] raise: ArgumentsCountMismatch.
	"a constant block with more than 3 arguments is compiled as a clean block"
	block := [ :x :y :z :a | 0 ].
	self assert: block class equals: CleanBlockClosure.
	self should: [ block cull: 1 cull: 2 ] raise: ArgumentsCountMismatch.

	"Full blocks: they read the outer temporary offset"
	block := [ offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2) equals: 10.
	block := [ :x | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2) equals: 11.
	block := [ :x :y | x + y + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2) equals: 13.
	block := [ :x :y :z | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self should: [ block cull: 1 cull: 2 ] raise: ArgumentsCountMismatch.
	block := [ :x :y :z :a :b | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self should: [ block cull: 1 cull: 2 ] raise: ArgumentsCountMismatch
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testCullCullCull [
	"cull:cull:cull: evaluates the block with as many of the three arguments as it takes.
	Constant blocks implement it themselves, clean and full blocks use BlockClosure>>#cull:cull:cull:.
	Each block checks its class, so that all three kinds stay covered."
	
	| offset block |
	offset := 10.

	"Constant blocks: they only answer a literal, and take at most 3 arguments"
	block := [  ].
	self assert: block class equals: ConstantBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) isNil.
	block := [ 0 ].
	self assert: block class equals: ConstantBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 0.
	block := [ :x | 0 ].
	self assert: block class equals: ConstantBlockClosure1Arg.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 0.
	block := [ :x :y | 0 ].
	self assert: block class equals: ConstantBlockClosure2Arg.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 0.
	block := [ :x :y :z | 0 ].
	self assert: block class equals: ConstantBlockClosure3Arg.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 0.

	"Clean blocks: no reference to self, instance variables or outer temporaries"
	block := [ 1 + 2 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 3.
	block := [ :x | x + 2 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 3.
	block := [ :x :y | x + y ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 3.
	block := [ :x :y :z | x + y + z ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 6.
	"a constant block with more than 3 arguments is compiled as a clean block"
	block := [ :x :y :z :a | 0 ].
	self assert: block class equals: CleanBlockClosure.
	self should: [ block cull: 1 cull: 2 cull: 3 ] raise: ArgumentsCountMismatch.

	"Full blocks: they read the outer temporary offset"
	block := [ offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 10.
	block := [ :x | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 11.
	block := [ :x :y | x + y + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 13.
	block := [ :x :y :z | x + y + z + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3) equals: 16.
	block := [ :x :y :z :a | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self should: [ block cull: 1 cull: 2 cull: 3 ] raise: ArgumentsCountMismatch.
	block := [ :x :y :z :a :b | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self should: [ block cull: 1 cull: 2 cull: 3 ] raise: ArgumentsCountMismatch
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testCullCullCullCull [
	"cull:cull:cull:cull: evaluates the block with as many of the four arguments as it takes.
	Constant blocks implement it themselves, clean and full blocks use BlockClosure>>#cull:cull:cull:cull:.
	Each block checks its class, so that all three kinds stay covered."

	| offset block |
	offset := 10.

	"Constant blocks: they only answer a literal, and take at most 3 arguments"
	block := [  ].
	self assert: block class equals: ConstantBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) isNil.
	block := [ 0 ].
	self assert: block class equals: ConstantBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 0.
	block := [ :x | 0 ].
	self assert: block class equals: ConstantBlockClosure1Arg.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 0.
	block := [ :x :y | 0 ].
	self assert: block class equals: ConstantBlockClosure2Arg.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 0.
	block := [ :x :y :z | 0 ].
	self assert: block class equals: ConstantBlockClosure3Arg.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 0.

	"Clean blocks: no reference to self, instance variables or outer temporaries"
	block := [ 1 + 2 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 3.
	block := [ :x | x + 2 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 3.
	block := [ :x :y | x + y ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 3.
	block := [ :x :y :z | x + y + z ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 6.
	block := [ :x :y :z :a | x + y + z + a ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 10.
	"a constant block with more than 3 arguments is compiled as a clean block"
	block := [ :x :y :z :a | 0 ].
	self assert: block class equals: CleanBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 0.
	block := [ :x :y :z :a :b | x ].
	self assert: block class equals: CleanBlockClosure.
	self should: [ block cull: 1 cull: 2 cull: 3 cull: 4 ] raise: ArgumentsCountMismatch.

	"Full blocks: they read the outer temporary offset"
	block := [ offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 10.
	block := [ :x | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 11.
	block := [ :x :y | x + y + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 13.
	block := [ :x :y :z | x + y + z + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 16.
	block := [ :x :y :z :a | x + y + z + a + offset ].
	self assert: block class equals: FullBlockClosure.
	self assert: (block cull: 1 cull: 2 cull: 3 cull: 4) equals: 20.
	block := [ :x :y :z :a :b | x + offset ].
	self assert: block class equals: FullBlockClosure.
	self should: [ block cull: 1 cull: 2 cull: 3 cull: 4 ] raise: ArgumentsCountMismatch
]

{ #category : 'tests - loops' }
BlockClosureTest >> testDoWhileFalse [

	| result number |
	
	number := 1.
	result := [ number := number + 1. number * 2 ] doWhileFalse: [ number > 5 ].
	self assert: number equals: 6.
	self assert: result equals: 12.
	
	number := 1.
	result := [ number := number + 1. number * 2 ] doWhileFalse: [ number < 5 ].
	self assert: number equals: 2.
	self assert: result equals: 4.
	
	result := [ ] doWhileFalse: [ true ].
	self assert: result equals: nil
]

{ #category : 'tests - loops' }
BlockClosureTest >> testDoWhileTrue [

	| result number |
	
	number := 1.
	result := [ number := number + 1. number * 2 ] doWhileTrue: [ number < 5 ].
	self assert: number equals: 5.
	self assert: result equals: 10.
	
	number := 1.
	result := [ number := number + 1. number * 2 ] doWhileTrue: [ number > 5 ].
	self assert: number equals: 2.
	self assert: result equals: 4.
	
	result := [ ] doWhileTrue: [ false ].
	self assert: result equals: nil
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testHasNonLocalReturn [

	self assert: [ ^self  ] hasNonLocalReturn.
	self deny: [ 1 + 2 ] hasNonLocalReturn.
	self deny: [ self printString ] hasNonLocalReturn.

	"nested blocks"
	self assert: [ 1 > 2 ifTrue: [ ^self ] ] hasNonLocalReturn.
	self assert: [ #(1) do: [ ^self ] ] hasNonLocalReturn
]

{ #category : 'tests' }
BlockClosureTest >> testHomeMethod [
	<compilerOptions: #(+ #optionConstantBlockClosure) >
	| block |
	"block with non-local return, will go via #home"
	block := [ ^self ].
	self assert: block homeMethod equals: thisContext method.
	self assert: block homeMethod equals: block home method.
	self assert: block homeMethod equals: block compiledBlock outerCode method.
	"constant block does not know the outerContext, but can discover home method
	statically"
	block := [ ].
	self assert: block home isNil.
	self assert: block homeMethod equals: thisContext method.
	self assert: block homeMethod equals: block compiledBlock outerCode method.
	"nested block"
	block := [[]] value.
	self assert: block home isNil.
	self assert: block homeMethod equals: thisContext method.
	self assert: block homeMethod equals: block compiledBlock outerCode method
]

{ #category : 'tests - testing' }
BlockClosureTest >> testIsClean [

	| local |
	local := #testIsClean.
	self assert: [] isClean. "closes over nothing at all"
	self assert: [thisContext] isClean. "we can access the context"
	self assert: [BlockClosure] isClean. "we can access globals"
	self assert: [
		| local2 | true ifTrue: [local2 := 1 ] ] isClean. "optimized blocks are clean"
	self assert: [:a :b| a < b] isClean. "accesses only arguments"
	self assert: [:a :b| | s | s := a + b. s even] isClean. "accesses only local variables"
	self deny: [^nil] isClean. "closes over home (^-return)"
	self deny: [self] isClean. "closes over the receiver"
	self deny: [ aBlock ] isClean. "accesses ivar"
	self deny: [super testIsClean] isClean. "closes over the receiver"
	self deny: [contextOfaBlock] isClean. "closes over the receiver (to access the inst var contextOfaBlockContext)"
	self deny: [local] isClean. "closes over local variable of outer context"
	
	"an inner non-clean block does not mean that the outer block is not clean"
	self assert: [ :x | x do: [ x + 1 ] ] isClean.
	"but if we access self or return, it is"
	self deny: [ :x | x do: [ ^x] ] isClean.
	self deny: [ :x | x do: [ self] ] isClean.
	self deny: [ :x | x do: [ super testIsClean ] ] isClean.
	self deny: [ :x | x do: [ aBlock] ] isClean
]

{ #category : 'tests' }
BlockClosureTest >> testLiteralEqual [
	"Check that if we have two clean blocks with the same code, they are not #literalEqual:"
	| methodToTest compiledBlocks |
	methodToTest := self class compiler
		options: #(+ optionCleanBlockClosure);
		source: 'twoCleanBlocks

	| value |
	[3].
	"just two clean blocks"
	[3].';
		compileOrFail.

	compiledBlocks := methodToTest literals select: [ :each | each isBlock ].
	self assert: compiledBlocks size equals: 2.
	self deny: (compiledBlocks first literalEqual: compiledBlocks second).
	"Clean blocks are not equal as they have a different compiledBlock"
	self deny: compiledBlocks first equals: compiledBlocks second
]

{ #category : 'tests' }
BlockClosureTest >> testNew [
	self	should: [Context new: 5] raise: Error.
	[Context new: 5]
		onErrorDo: [:error | self assert: error description equals: 'Error: Contexts must only be created with newForMethod:'].
	[Context new]
		onErrorDo: [:error | self assert: error description equals: 'Error: Contexts must only be created with newForMethod:'].
	[Context basicNew]
		onErrorDo: [:error | self assert: error description equals: 'Error: Contexts must only be created with newForMethod:']
]

{ #category : 'tests' }
BlockClosureTest >> testNoArguments [
	| block1 block2 |
	"avoid compile error in GemStone"
	block1 := [ :arg | 1 + 2 ].
	block2 := [ :arg1 :arg2 | 1 + 2 ].
	[ 10 timesRepeat: block1 ] onErrorDo: [ :err | self assert: err description equals: 'ArgumentsCountMismatch: This block accepts 1 argument, but was called with 0 arguments.' ].
	[ 10 timesRepeat: block2 ] onErrorDo: [ :err | self assert: err description equals: 'ArgumentsCountMismatch: This block accepts 2 arguments, but was called with 0 arguments.' ]
]

{ #category : 'tests' }
BlockClosureTest >> testOnErrorDo [

	self assert: ([1 foo ] onErrorDo: [:err | 'huh?']) equals: 'huh?'
]

{ #category : 'tests - on-fork' }
BlockClosureTest >> testOnFork [
	"Test that if code runs without errors, there is no fork! "

	| result1 result2 |
	result2 := nil.
	result1 := [ 1 ] on: Exception fork: [ result2 := 2 ].

	Processor yield.

	self assert: result1 equals: 1.
	self assert: result2 isNil
]

{ #category : 'tests - on-fork' }
BlockClosureTest >> testOnForkErrorExecutesBlock [
	"Test that if code runs with error, there is fork"

	| result sema |
	sema := Semaphore new.
	result := nil.
	[ 1 / 0 ]
		on: Exception
		fork: [ result := 2.
			sema signal ].

	sema wait.
	"and of course result should be not nil "
	self assert: result equals: 2
]

{ #category : 'tests - on-fork' }
BlockClosureTest >> testOnForkErrorOnSeparateProcess [
	"Test that if code runs with error, there is fork"

	| forkedProc sema |
	sema := Semaphore new.
	[ 1 / 0 ] on: Exception fork: [
		forkedProc := Processor activeProcess.
		sema signal ].

	sema wait.
	self deny: forkedProc identicalTo: Processor activeProcess
]

{ #category : 'tests - on-fork' }
BlockClosureTest >> testOnForkErrorReturnsNil [
	"Test that if code runs with error, there is fork"

	| result sema |

	sema := Semaphore new.
	result := [ 1/0 ] on: Exception fork: [ sema signal. ].

	sema wait.
	"in case of error, evaluation result should be nil"
	self assert: result isNil
]

{ #category : 'tests - on-fork' }
BlockClosureTest >> testOnForkErrorTakesLessThanOneSecond [
	"Test that if code runs with error, there is fork"

	| sema timeout |
	self
		flag: 'This test is too brittle, failing often on Windows CI';
		skip.

	self flag: 'The following line makes the test pass under headless linux. Everywhere else this test works'.
	OSPlatform current isUnix ifTrue: [ (Delay forMilliseconds: 1) wait ].

	sema := Semaphore new.
	[ 1 / 0 ] on: Exception fork: [ sema signal ].

	timeout := sema waitTimeoutSeconds: 1.
	self assert: timeout identicalTo: false
]

{ #category : 'tests - on-fork' }
BlockClosureTest >> testOnForkSplit [
	"Test that when forking, the stack are split correctly (there is no any contexts referenced by both processes)"

	| sema timeout forkedContexts myContexts c |

	self flag: 'This test is too brittle, failing often on CI'; skip.

	sema := Semaphore new.

	[ 1/0 ] on: Exception fork: [  | ctx |
		forkedContexts := IdentitySet new.
		ctx := thisContext.
		[ ctx isNotNil ] whileTrue: [ forkedContexts add: ctx. ctx := ctx sender ].
		sema signal ].

	timeout := (sema waitTimeoutSeconds: 1).
	self assert: timeout == false description: 'fork lasted more than one second'.

	myContexts := IdentitySet new.
	c := thisContext.
	[ c isNotNil ] whileTrue: [ myContexts add: c. c := c sender ].

	self assert: (myContexts noneSatisfy: [:b | forkedContexts includes: b ]) description: 'myContexts are not within forkedContexts'.
	self assert: (forkedContexts noneSatisfy: [:b | myContexts includes: b ]) description: 'forkedContexts are not within myContexts'
]

{ #category : 'tests' }
BlockClosureTest >> testOneArgument [
	| c |
	c := OrderedCollection new.
	c add: 'hello'.
	[ c do: [ 1 + 2 ] ] onErrorDo: [ :err | self assert: err description equals: 'ArgumentsCountMismatch: This block accepts 0 arguments, but was called with 1 argument.' ].
	[ c do: [ :arg1 :arg2 | 1 + 2 ] ] onErrorDo: [ :err | self assert: err description equals: 'ArgumentsCountMismatch: This block accepts 2 arguments, but was called with 1 argument.' ]
]

{ #category : 'tests - printing' }
BlockClosureTest >> testPrintOn [

	self assert: [ 1 + 2 ] printString equals: '[ ] in BlockClosureTest>>#testPrintOn'
]

{ #category : 'tests' }
BlockClosureTest >> testSetUp [
	"Note: In addition to verifying that the setUp worked the way it was expected to, testSetUp is used to illustrate the meaning of the simple access methods, methods that are not normally otherwise 'tested'"

	self assert: aBlock home equals: contextOfaBlock.
	self assert: aBlock receiver equals: self.
	"Depending on the closure implementation, it's either a compiled block, a compiled method or nil."
	self assert: (aBlock method isNil or: [ aBlock method isKindOf: CompiledCode ])
]

{ #category : 'tests' }
BlockClosureTest >> testSourceNodeOptimized [
	| block |
	block := [ :ctx | [ ctx atEnd ] whileTrue: [ 1 + 2 ] ].
	self assert: block sourceNode sourceCode equals: '[ :ctx | [ ctx atEnd ] whileTrue: [ 1 + 2 ] ]'
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testValueWithArguments [

	self shouldnt: [ aBlock valueWithArguments: #() ] raise: ArgumentsCountMismatch.

	self should: [ aBlock valueWithArguments: #(1) ] raise: ArgumentsCountMismatch
		withExceptionDo: [ :err |
			self assert: err expectedArgumentsCount equals: 0.
			self assert: err calledArgumentsCount equals: 1 ].

	self should: [ [ :i | 3 + 4 ] valueWithArguments: #(1 2) ] raise: ArgumentsCountMismatch
		withExceptionDo: [ :err |
			self assert: err expectedArgumentsCount equals: 1.
			self assert: err calledArgumentsCount equals: 2 ]
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testValueWithArgumentsWithOrderedCollection [

	self
		shouldnt: [ aBlock valueWithArguments: #() asOrderedCollection ]
		raise: ArgumentsCountMismatch.

	self
		should: [ aBlock valueWithArguments: #(1) asOrderedCollection ]
		raise: ArgumentsCountMismatch
		withExceptionDo: [ :err |
			self assert: err expectedArgumentsCount equals: 0.
			self assert: err calledArgumentsCount equals: 1 ].

	self
		should: [ [ :i | 3 + 4 ] valueWithArguments: #(1 2) asOrderedCollection ]
		raise: ArgumentsCountMismatch
		withExceptionDo: [ :err |
			self assert: err expectedArgumentsCount equals: 1.
			self assert: err calledArgumentsCount equals: 2 ]
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testValueWithExit [
	self assert: [:exit | 1 ] valueWithExit equals: 1
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testValueWithExitBreak [
	| val |
	[ :break |
	1 to: 10 do: [ :i |
		val := i.
		i = 4 ifTrue: [ break value ] ] ] valueWithExit.

	self assert: val equals: 4
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testValueWithExitContinue [
	| val last |
	val := 0.

	1 to: 10 do: [ :i |
		[ :continue |
		i = 4 ifTrue: [ continue value ].
		val := val + 1.
		last := i ] valueWithExit ].

	self assert: val equals: 9.
	self assert: last equals: 10
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testValueWithPossibleArgs [
	| block blockWithArg blockWith2Arg |
	block := [ 1 ].
	blockWithArg := [ :arg | arg ].
	blockWith2Arg := [ :arg1 :arg2 | {arg1 . arg2} ].
	self assert: (block valueWithPossibleArgs: #()) equals: 1.
	self assert: (block valueWithPossibleArgs: #(1)) equals: 1.
	self assert: (blockWithArg valueWithPossibleArgs: #()) isNil.
	self assert: (blockWithArg valueWithPossibleArgs: #(1)) equals: 1.
	self assert: (blockWithArg valueWithPossibleArgs: #(1 2)) equals: 1.
	self assert: (blockWith2Arg valueWithPossibleArgs: #()) equals: {nil . nil}.
	self assert: (blockWith2Arg valueWithPossibleArgs: #(1)) equals: {1 . nil}.
	self assert: (blockWith2Arg valueWithPossibleArgs: #(1 2)) equals: #(1 2).
	self assert: (blockWith2Arg valueWithPossibleArgs: #(1 2 3)) equals: #(1 2)
]

{ #category : 'tests - evaluating' }
BlockClosureTest >> testValueWithPossibleArgument [
	| block blockWithArg blockWith2Arg |
	block := [ 1 ].
	blockWithArg := [ :arg | arg ].
	blockWith2Arg := [ :arg1 :arg2 | {arg1 . arg2} ].

	self assert: (block valueWithPossibleArgument: 1) equals: 1.

	self assert: (blockWithArg valueWithPossibleArgument: 1) equals: 1.

	self assert: (blockWith2Arg valueWithPossibleArgument: 1) equals: {1 . nil}
]

{ #category : 'tests - loops' }
BlockClosureTest >> testWhileFalseKeepsStackDepth [
	"The block is in a variable: the compiler does not inline the loop"

	| block depths |
	depths := OrderedCollection new.
	block := [
		depths add: (thisContext depthBelow: nil).
		depths size = 5 ].
	block whileFalse.
	self assert: depths size equals: 5.
	self assert: depths last equals: depths first
]

{ #category : 'tests - loops' }
BlockClosureTest >> testWhileFalseWithBlockKeepsStackDepth [
	"The block is in a variable: the compiler does not inline the loop"

	| block depths turns |
	depths := OrderedCollection new.
	turns := 0.
	block := [
		depths add: (thisContext depthBelow: nil).
		depths size = 5 ].
	self assert: (block whileFalse: [ turns := turns + 1 ]) equals: nil.
	self assert: depths size equals: 5.
	self assert: turns equals: 4.
	self assert: depths last equals: depths first
]

{ #category : 'tests - loops' }
BlockClosureTest >> testWhileTrueKeepsStackDepth [
	"The block is in a variable: the compiler does not inline the loop"

	| block depths |
	depths := OrderedCollection new.
	block := [
		depths add: (thisContext depthBelow: nil).
		depths size < 5 ].
	block whileTrue.
	self assert: depths size equals: 5.
	self assert: depths last equals: depths first
]

{ #category : 'tests - loops' }
BlockClosureTest >> testWhileTrueWithBlockKeepsStackDepth [
	"The block is in a variable: the compiler does not inline the loop"

	| block depths turns |
	depths := OrderedCollection new.
	turns := 0.
	block := [
		depths add: (thisContext depthBelow: nil).
		depths size < 5 ].
	self assert: (block whileTrue: [ turns := turns + 1 ]) equals: nil.
	self assert: depths size equals: 5.
	self assert: turns equals: 4.
	self assert: depths last equals: depths first
]
