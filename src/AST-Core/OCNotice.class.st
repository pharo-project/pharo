"
I represent a problem that the parser or the semantic analysis found in source code: an error or a warning attached to an AST node (`node`) with a human readable text (`messageText`). I am the root of the notice hierarchy:
- `OCErrorNotice`: the code is faulty (an undefined variable, a store into a read-only variable...);
- `OCSyntaxErrorNotice`: the implicit notice of an `OCParseErrorNode`, the code could not be parsed;
- `OCUndeclaredVariableNotice`: a reference to an undeclared variable, which an interactive tool may offer to repair;
- `OCWarningNotice`: the code is valid but suspicious (an unused or shadowing variable...).

Notices let the compiler collect all the problems of a method in the AST instead of stopping at the first one, and let tools (the compiler, the syntax highlighter, the refactorings) decide what to do with them.

## Examples

```
OCNotice instanceOnVariableNode
```

## Design Rationale

- A notice is data attached to the AST, not an exception. Parsing and semantic analysis can go on after a problem and report all of them at once (`OCProgramNode>>#allNotices`). Turning a notice into an exception is an explicit decision: `signalError` signals an `OCCodeError` holding me.
- My kind (error, syntax error, warning) is given by my class and answered by `isError`, `isSyntaxError` and `isWarning`. `errorLevel` turns it into a number, and `<=` sorts notices with errors first, then by position in the source, so that tools report the most important problem first.
- `reparatorFor:` lets an interactive compilation ask a notice how to fix the code: by default I answer the generic reparator of the interactive API, `OCUndeclaredVariableNotice` answers one dedicated to undeclared variables (declaring them, fixing a typo...).

## Usage

Who creates notices and who uses them:
1. The parser and the semantic analysis create them and attach them to the faulty node:
	- `OCProgramNode>>#addError:` creates an `OCErrorNotice` and `OCProgramNode>>#addWarning:` an `OCWarningNotice`; `OCASTSemanticAnalyzer` (e.g. `unusedVariable:`, `shadowing:withVariable:`, `storeIntoReadOnlyVariable:`) and `OCParser` call them;
	- `OCParseErrorNode>>#initialize` creates its `OCSyntaxErrorNotice`;
	- `OCASTSemanticAnalyzer>>#undeclaredVariable:` creates an `OCUndeclaredVariableNotice`.
2. The node keeps them (`OCProgramNode>>#notices`); `allNotices`, `errorNotices` and `warningNotices` collect them over a tree.
3. Clients read them: `OpalCompiler>>#doParse` and `OCProgramNode>>#checkFaulty:` signal the errors (`signalError`) when the compilation must fail, `OCInteractiveAPI>>#checkNotice:requestor:` shows them to the user and offers repairs, `SHRBTextStyler>>#style:ast:` highlights the faulty ranges.

A notice is created once by the analysis and not changed afterwards. It lives as long as the AST it is attached to.

## Invariants and Assumptions

- `position` and `description` need `node` to be set: a notice is always attached to a node of a parsed tree.
"
Class {
	#name : 'OCNotice',
	#superclass : 'Object',
	#instVars : [
		'messageText',
		'node'
	],
	#category : 'AST-Core-Notice',
	#package : 'AST-Core',
	#tag : 'Notice'
}

{ #category : 'instances' }
OCNotice class >> instanceOnVariableNode [
	"A notice attached to the variable node of the expression `x + 1`."

	<sampleInstance>
	| node |
	node := (OCParser parseExpression: 'x + 1') receiver.
	^ self new
		  node: node;
		  messageText: 'Something to report about x';
		  yourself
]

{ #category : 'comparing' }
OCNotice >> <= other [

	self errorLevel = other errorLevel ifFalse: [
		^ self errorLevel > other errorLevel ]. "Errors before warnings"
	^ self position <= other position
]

{ #category : 'accessing' }
OCNotice >> description [

	^ String streamContents: [ :stream |
		  stream
			  nextPutAll: self class name;
			  nextPutAll: ' '.
		  node methodNode
			  ifNotNil: [ :methodNode |
				  stream
					  nextPutAll: (methodNode methodClass
							   ifNotNil: [ :class | class name ]
							   ifNil: [ '???' ]);
					  nextPutAll: '>>#';
					  nextPutAll: node methodNode selector ]
			  ifNil: [ '???>>#???' ].
		  stream
			  nextPutAll: ' ';
			  print: self position;
			  nextPutAll: ':';
			  nextPutAll: self messageText.
		  node methodNode ifNotNil: [
			  stream
				  nextPutAll: '->';
				  nextPutAll:
					  (node sourceCode asString withBlanksCondensed
						   truncateWithElipsisTo: 60) ] ]
]

{ #category : 'error handling' }
OCNotice >> errorLevel [

	self isSyntaxError ifTrue: [ ^ 3 ].
	self isError ifTrue: [ ^ 2 ].
	self isWarning ifTrue: [ ^ 1 ].
	^ 0
]

{ #category : 'inspecting' }
OCNotice >> inspectionSource: aBuilder [
	<inspectorPresentationOrder: 30 title: 'Source'>
	
	^ node inspectionSource: aBuilder
]

{ #category : 'testing' }
OCNotice >> isError [

	^ false
]

{ #category : 'testing' }
OCNotice >> isErrorOn: anOpalCompiler [

	^ false
]

{ #category : 'testing' }
OCNotice >> isSyntaxError [

	^ false
]

{ #category : 'testing' }
OCNotice >> isUndeclaredNotice [

	^ false
]

{ #category : 'testing' }
OCNotice >> isWarning [

	^ false
]

{ #category : 'testing' }
OCNotice >> isWarningOn: anOpalCompiler [ 
	
	^ (self isErrorOn: anOpalCompiler) not
]

{ #category : 'accessing' }
OCNotice >> messageText [

	^ messageText
]

{ #category : 'signaling' }
OCNotice >> messageText: aString [

	messageText := aString
]

{ #category : 'accessing' }
OCNotice >> node [

	^ node
]

{ #category : 'accessing' }
OCNotice >> node: anObject [

	node := anObject
]

{ #category : 'error handling' }
OCNotice >> position [

	^ node start
]

{ #category : 'printing' }
OCNotice >> printOn: aStream [

	aStream
		nextPutAll: self class name;
		nextPutAll: '(';
		print: self position;
		nextPutAll: ':';
		nextPutAll: self messageText;
		nextPutAll: ')'
]

{ #category : 'signalling' }
OCNotice >> signalError [
	"If a debugger is opened here, it means that a code error (syntax error or semantic error)
	was uncaught while compiling some code.
	Inspect `self` to get a view of the problematic source code.

	Resuming the error (proceed) will continue the compilation anyway, but might produce an
	executable code that will signal runtime errors at runtime.
	However, it allows you to repair and recompile the code at your own time.

	If you close the debugger, then we will all forgot this ever happen."

	OCCodeError new
		notice: self;
		signal
]
