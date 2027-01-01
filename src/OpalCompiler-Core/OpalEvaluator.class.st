"
I evaluate code: I compile it with a compiler, and I execute the result on a receiver. I do not interact with the user.

I know the receiver. The compiler only knows its class, to find the variables that the code uses.

A compilation error and an execution error are different:
- If the code I receive does not compile, I execute nothing. I evaluate the block of `onCompilationError:` with an `OCCompilationError`, that knows all the notices, and I answer its value. Without that block, I signal an `OCCodeError`.
- An error of the execution is signaled as any other error, and never evaluates that block. This is also the case when the code compiles other code that has an error.

```
OpalEvaluator new
	onCompilationError: [ :error | error errorNotices collect: [ :notice | notice messageText ] ];
	evaluate: '1 +'
```

By default I use a new compiler. Use `OpalEvaluator class>>#compiler:` to give me another compiler, for example the one of a class. I set the class and the context of the code, not the compiler you give me.
"
Class {
	#name : 'OpalEvaluator',
	#superclass : 'Object',
	#instVars : [
		'compilationErrorBlock',
		'compiler',
		'receiver'
	],
	#category : 'OpalCompiler-Core-FrontEnd',
	#package : 'OpalCompiler-Core',
	#tag : 'FrontEnd'
}

{ #category : 'instance creation' }
OpalEvaluator class >> compiler: aCompiler [

	^ self new
		  compiler: aCompiler;
		  yourself
]

{ #category : 'adding' }
OpalEvaluator >> addParsePlugin: anOCDynamicASTCompilerPlugin [

	compiler addParsePlugin: anOCDynamicASTCompilerPlugin
]

{ #category : 'adding' }
OpalEvaluator >> addPlugin: aPlugin [

	compiler addPlugin: aPlugin
]

{ #category : 'accessing' }
OpalEvaluator >> bindings: aCollection [

	compiler bindings: aCollection
]

{ #category : 'private' }
OpalEvaluator >> compiler: aCompiler [

	compiler := aCompiler.
	self receiver: receiver.
	self permitFaulty: false
]

{ #category : 'adding' }
OpalEvaluator >> context: aContext [
	"Evaluate in aContext: the code sees its temporaries, and `self` is its receiver"

	compiler context: aContext.
	receiver := aContext receiver
]

{ #category : 'accessing' }
OpalEvaluator >> environment: anEnvironment [

	compiler environment: anEnvironment
]

{ #category : 'accessing' }
OpalEvaluator >> evaluate: aString [

	| compilationResult |
	compiler source: aString.
	compilationResult := compiler doCompile.

	compilationResult isError ifTrue: [
		compilationErrorBlock ifNotNil: [ ^ compilationErrorBlock cull: compilationResult compilationError ].
		compilationResult errorNotices do: [ :notice | notice signalError ].
		^ nil
	].

	^ receiver withArgs: #(  ) executeMethod: compilationResult compiledMethod
]

{ #category : 'initialization' }
OpalEvaluator >> initialize [

	super initialize.
	self compiler: OpalCompiler new
]

{ #category : 'accessing' }
OpalEvaluator >> logged: aBoolean [

	compiler logged: aBoolean
]

{ #category : 'accessing' }
OpalEvaluator >> onCompilationError: aFullBlockClosure [
	"Evaluate aFullBlockClosure with an `OCCompilationError` if the code does not compile. It is not used for the errors of the execution"

	compilationErrorBlock := aFullBlockClosure
]

{ #category : 'public access' }
OpalEvaluator >> permitFaulty: aBoolean [

	compiler permitFaulty: aBoolean.
	compiler permitUndeclared: aBoolean
]

{ #category : 'adding' }
OpalEvaluator >> receiver: aReceiver [

	receiver := aReceiver.
	compiler semanticScope: (OCClassDoItSemanticScope targetingClass: receiver class)
]
