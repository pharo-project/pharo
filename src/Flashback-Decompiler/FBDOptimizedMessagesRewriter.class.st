"
I am a tool that allows you to reoptimize messages into a decompiled method.

I receive an AST and I replace non-optimized message nodes that have been reconstructed by the AST builder into optimized message nodes, then I return the AST.

Public API : use rewriteAST: to transform it with optimized messages.

example: FBDOptimizedMessagesRewriter rewriteAST: (Object >> #asString ) ast.

I only rewrite nodes with ""reconstructed"" property to ensure that I reoptimize only the messages that were optimized in the non-decompiled method.
"
Class {
	#name : 'FBDOptimizedMessagesRewriter',
	#superclass : 'OCProgramNodeVisitor',
	#category : 'Flashback-Decompiler-Utilities',
	#package : 'Flashback-Decompiler',
	#tag : 'Utilities'
}

{ #category : 'public api' }
FBDOptimizedMessagesRewriter class >> rewriteAST: ast [
	self new rewriteAST: ast
]

{ #category : 'private' }
FBDOptimizedMessagesRewriter >> analyseSeq: seq [
	"Checks if consecutive messages have the same receiver. If not, creates a cascade"

	| currentCascade ignoredSelectors |
	currentCascade := OrderedCollection new.
	ignoredSelectors := #(#ifTrue:ifFalse: #whileTrue: #whileFalse: #whileTrue #whileFalse #ifTrue: #ifFalse: #ifFalse:#ifTrue).
	
	seq statements
		do: [ :each |
			(each isMessage and: [ (ignoredSelectors includes: each selector) not])
				ifFalse: [ self rewriteSeq: seq with: currentCascade ]
				ifTrue: [
					currentCascade
						ifNotEmpty: [
							currentCascade last receiver = each receiver
								ifFalse: [ self rewriteSeq: seq with: currentCascade ] ].
					currentCascade add: each ] ].
	self rewriteSeq: seq with: currentCascade
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> areArgumentsBlocks: msgNode [
	^ msgNode arguments allSatisfy: [ :arg | arg isBlock ]
]

{ #category : 'converting' }
FBDOptimizedMessagesRewriter >> convertToAnd: msgNode [
	msgNode selector: (OCSelectorNode value: #and:).
	msgNode arguments: {msgNode arguments first}
]

{ #category : 'converting' }
FBDOptimizedMessagesRewriter >> convertToIfFalse: msgNode [
	msgNode selector: (OCSelectorNode value: #ifFalse:).
	msgNode arguments: {msgNode arguments second}
]

{ #category : 'converting' }
FBDOptimizedMessagesRewriter >> convertToIfNil: msgNode [
	msgNode selector: (OCSelectorNode value: #ifNil:).
	msgNode arguments: {msgNode arguments first}
]

{ #category : 'converting' }
FBDOptimizedMessagesRewriter >> convertToIfNilIfNotNil: msgNode [
	msgNode receiver: msgNode receiver receiver.
	msgNode selector: (OCSelectorNode value: #ifNil:ifNotNil:)
]

{ #category : 'converting' }
FBDOptimizedMessagesRewriter >> convertToIfNotNil: msgNode [
	msgNode selector: (OCSelectorNode value: #ifNotNil:).
	msgNode arguments: {msgNode arguments last}
]

{ #category : 'converting' }
FBDOptimizedMessagesRewriter >> convertToIfTrue: msgNode [
	msgNode selector: (OCSelectorNode value: #ifTrue:).
	msgNode arguments: {msgNode arguments first}
]

{ #category : 'converting' }
FBDOptimizedMessagesRewriter >> convertToOr: msgNode [
	msgNode selector: (OCSelectorNode value: #or:).
	msgNode arguments: {msgNode arguments second}
]

{ #category : 'converting' }
FBDOptimizedMessagesRewriter >> convertWhileTrueToToByDo: msgNode start: start end: end by: incrValue incrVariable: incrVar assignement: assignement [
	| selector arguments loopBlock |
	loopBlock := msgNode arguments last.
	loopBlock arguments: {incrVar}.
	loopBlock statements removeLast.
	incrValue value = 1
		ifTrue: [
			selector := #to:do: .
			arguments := {end . loopBlock} ]
		ifFalse: [
			selector := #to:by:do: .
			arguments := {end . incrValue . loopBlock} ].
	msgNode
		receiver: start;
		selector: (OCSelectorNode value: selector);
		arguments: arguments.
	self removeTempFromSequence: msgNode parent temp: incrVar.
	msgNode parent removeNode: assignement
]

{ #category : 'private' }
FBDOptimizedMessagesRewriter >> extractStartValue: msgNode startTemp: startTemp [
	| assignement indexOfMsg |
	indexOfMsg := msgNode parent statements indexOf: msgNode.
	indexOfMsg = 1
		ifTrue: [ ^ nil ].
	assignement := msgNode parent statements at: indexOfMsg - 1.
	(assignement isAssignment and: [ assignement variable = startTemp])
		ifFalse: [ ^ nil ].
	^ assignement value
]

{ #category : 'handling' }
FBDOptimizedMessagesRewriter >> handleIfFalse: msgNode [
	(self isIfNilIfNotNil: msgNode)
		ifTrue: [
			msgNode receiver: msgNode receiver receiver.
			msgNode selector: (OCSelectorNode value: #ifNotNil:) ]
]

{ #category : 'handling' }
FBDOptimizedMessagesRewriter >> handleIfNilIfNotNil: msgNode [
	(self isIfNil: msgNode)
		ifTrue: [ ^ self convertToIfNil: msgNode ].
	(self isIfNotNil: msgNode)
		ifTrue: [ ^ self convertToIfNotNil: msgNode ]
]

{ #category : 'handling' }
FBDOptimizedMessagesRewriter >> handleIfTrue: msgNode [
	(self isIfNilIfNotNil: msgNode)
		ifTrue: [
			msgNode receiver: msgNode receiver receiver.
			msgNode selector: (OCSelectorNode value: #ifNil:) ]
]

{ #category : 'handling' }
FBDOptimizedMessagesRewriter >> handleIfTrueIfFalse: msgNode [
	(self areArgumentsBlocks: msgNode) ifFalse: [ ^ self ].
	(self isIfFalse: msgNode) ifTrue: [ ^ self convertToIfFalse: msgNode ].
	(self isIfTrue: msgNode) ifTrue: [ ^ self convertToIfTrue: msgNode ].
 	(self isAnd: msgNode) ifTrue: [ ^self convertToAnd: msgNode ].
	(self isOr: msgNode) ifTrue: [ ^ self convertToOr: msgNode ].
	(self isIfNilIfNotNil: msgNode) ifTrue: [ ^ self convertToIfNilIfNotNil: msgNode ]
]

{ #category : 'handling' }
FBDOptimizedMessagesRewriter >> handleWhileTrue: msgNode [

	| startTemp start end incrValue rcvr tempInit |
	(self isReceiverCorrectCondition: msgNode) ifFalse: [ ^ self ].

	rcvr := msgNode receiver body statements first.
	startTemp := rcvr receiver.
	start := (self extractStartValue: msgNode startTemp: startTemp) ifNil: [ ^ self handleWhileTrueWithLimitTemp: msgNode ].
	end := rcvr arguments first.
	tempInit := msgNode parent statements at: (msgNode parent statements indexOf: msgNode) - 1.

	(self isTempReferencedElsewhereWithout: msgNode or: tempInit) ifTrue: [ ^ self ].

	(self
		 hasCorrectIncrInstruction: msgNode
		 startTemp: startTemp
		 isPositiveLoop: ((self isPositiveLoopOrNil: rcvr) ifNil: [ ^ self ])) ifFalse: [ ^ self ].
	incrValue := msgNode arguments first body statements last value arguments first.
	^ self
		  convertWhileTrueToToByDo: msgNode
		  start: start
		  end: end
		  by: incrValue
		  incrVariable: startTemp
		  assignement: tempInit
]

{ #category : 'handling' }
FBDOptimizedMessagesRewriter >> handleWhileTrueWithLimitTemp: msgNode [
	"The compiler evaluates the limit of a to:do: into a temp when it is not a literal or a read-only variable.
	The receiver is evaluated first, then the limit, and the start value is pushed again as the value of the expression:
		i := start. limit := limitExpr. [ i <= limit ] whileTrue: [ ... . i := i + step ]. ... i ...
	We convert this into start to: limitExpr do: [ :i | ... ], which takes the place of the use of i"

	| rcvr startTemp limitTemp statements index startInit limitInit valueUse iteratorReferences incrValue |
	rcvr := msgNode receiver body statements first.
	startTemp := rcvr receiver.
	limitTemp := rcvr arguments first.
	(startTemp isVariable and: [ limitTemp isVariable ]) ifFalse: [ ^ self ].
	statements := msgNode parent statements.
	index := statements indexOf: msgNode.
	(index between: 3 and: statements size - 1) ifFalse: [ ^ self ].
	startInit := statements at: index - 2.
	limitInit := statements at: index - 1.
	valueUse := statements at: index + 1.
	(startInit isAssignment and: [ startInit variable = startTemp ]) ifFalse: [ ^ self ].
	(limitInit isAssignment and: [ limitInit variable = limitTemp ]) ifFalse: [ ^ self ].

	"the limit temp is only read by the condition"
	(msgNode arguments first referencesVariableNamed: limitTemp name) ifTrue: [ ^ self ].
	"the start value, pushed again after the limit, has one use: the statement following the loop.
	The decompiler marks it (see FBDDecompiler>>#pushTemporaryVariable:), as a read of the temp after the loop is not it"
	iteratorReferences := valueUse withAllChildren select: [ :node | node isVariable and: [ node name = startTemp name ] ].
	(iteratorReferences size = 1 and: [ iteratorReferences first hasProperty: #toDoValue ]) ifFalse: [ ^ self ].
	(statements anySatisfy: [ :statement |
		 (statement == msgNode or: [ statement == startInit or: [ statement == limitInit or: [ statement == valueUse ] ] ]) not and: [
			 (statement referencesVariableNamed: startTemp name) or: [ statement referencesVariableNamed: limitTemp name ] ] ]) ifTrue: [
		^ self ].

	(self
		 hasCorrectIncrInstruction: msgNode
		 startTemp: startTemp
		 isPositiveLoop: ((self isPositiveLoopOrNil: rcvr) ifNil: [ ^ self ])) ifFalse: [ ^ self ].
	incrValue := msgNode arguments first body statements last value arguments first.

	self
		convertWhileTrueToToByDo: msgNode
		start: startInit value
		end: limitInit value
		by: incrValue
		incrVariable: startTemp
		assignement: startInit.
	self removeTempFromSequence: msgNode parent temp: limitTemp.
	msgNode parent removeNode: limitInit.

	"the to:do: takes the place of the start value"
	valueUse == iteratorReferences first ifTrue: [ ^ msgNode parent removeNode: valueUse ].
	msgNode parent removeNode: msgNode.
	(valueUse withAllChildren detect: [ :node | node children anySatisfy: [ :child | child == iteratorReferences first ] ])
		replaceNode: iteratorReferences first
		withNode: msgNode
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> hasCorrectIncrInstruction: msgNode startTemp: startTemp isPositiveLoop: isPositiveLoop [
	| incrInstruction |
	incrInstruction := msgNode arguments first body statements last.
	incrInstruction isAssignment
		ifFalse: [ ^ false ].
	incrInstruction variable = startTemp
		ifFalse: [ ^ false ].
	incrInstruction value isMessage
		ifFalse: [ ^ false ].
	incrInstruction value selector = #+
		ifFalse: [ ^ false ].
	incrInstruction value receiver = startTemp
		ifFalse: [ ^ false ].
	incrInstruction value arguments first value isLiteral
		ifFalse: [ ^ false ].
	^ incrInstruction value arguments first value positive = isPositiveLoop
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isAnd: msgNode [
	| stmts |
	stmts := msgNode arguments second body statements.
	^ stmts size = 1 and: [ stmts first value = false ]
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isIfFalse: msgNode [
	^ msgNode arguments first body statements isEmpty
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isIfNil: msgNode [
	^ msgNode arguments second = msgNode receiver
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isIfNilIfNotNil: msgNode [
	msgNode receiver isMessage
		ifFalse: [ ^ false ].
	msgNode receiver selector = #==
		ifFalse: [ ^ false ].
	^ msgNode receiver arguments first value isNil
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isIfNotNil: msgNode [
	| stmts |
	stmts := msgNode arguments first body statements.
	^ stmts size = 1 and: [ stmts first = msgNode receiver ]
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isIfTrue: msgNode [
	^ msgNode arguments second body statements isEmpty
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isLastStatementReturnSelf: seq [
	^ seq parent isMethod and: [ seq statements last isReturn and: [ seq statements last value isSelfVariable ] ]
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isOr: msgNode [
	| stmts |
	stmts := msgNode arguments first body statements.
	^ stmts size = 1 and: [ stmts first value = true ]
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isPositiveLoopOrNil: rcvr [
	rcvr selector = #<=
		ifTrue: [ ^ true ].
	rcvr selector = #>=
		ifTrue: [ ^ false ].
	^ nil
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isReceiver1StatementBlock: msgNode [
	msgNode receiver isBlock
		ifFalse: [ ^ false ].
	^ msgNode receiver body statements size = 1
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isReceiverCorrectCondition: msgNode [
	| condition |
	(self isReceiver1StatementBlock: msgNode ) ifFalse: [ ^ false ].
	condition := msgNode receiver body statements first.
	^ condition isMessage and: [ condition isBinary ]
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isReconstructed: msg [
	^ msg hasProperty: #reconstructed
]

{ #category : 'testing' }
FBDOptimizedMessagesRewriter >> isTempReferencedElsewhereWithout: msgNode or: tempInit [

	| withoutNodes |
	
	withoutNodes := msgNode parent statements reject: [ :e | e == msgNode or: [ e == tempInit ] ].

	^ withoutNodes anySatisfy: [ :e | e referencesVariableNamed: tempInit variable name ]
]

{ #category : 'private' }
FBDOptimizedMessagesRewriter >> removeTempFromSequence: seq temp: temp [
	| temps |
	seq ifNil: [ ^self "2 to:do: in the same method, temp has already  been removed" ].
	seq isSequence ifFalse: [ ^ self removeTempFromSequence: seq parent temp: temp ].
	temps := seq temporaries reject: [ :tmp | tmp = temp ].
	temps size = seq temporaries size
		ifTrue: [ self removeTempFromSequence: seq parent temp: temp ]
		ifFalse: [ seq temporaries: temps ]
]

{ #category : 'public api' }
FBDOptimizedMessagesRewriter >> rewriteAST: aMethodNode [
	self visitNode: aMethodNode.
	^ aMethodNode
]

{ #category : 'rewriting' }
FBDOptimizedMessagesRewriter >> rewriteSeq: seq with: currentCascade [
	currentCascade size > 1
		ifTrue: [ self rewriteStatements: currentCascade in: seq ].
		currentCascade removeAll
]

{ #category : 'rewriting' }
FBDOptimizedMessagesRewriter >> rewriteStatements: statements in: seq [
"You have to remove the first statement from the collection before removing all nodes in the sequence.
RemoveNode first uses == to detect the node , then =
So if you don't remove the first statement of the collection (which has been replaced by the cascade and no longer exists), then this will remove all nodes = to first node (and not ==).
So if you have the same node twice in the sequence, and this node is the first message of a cascade, then all occurrences of this node would be removed"

	seq replaceNode: statements first withNode: (OCCascadeNode messages: statements copy).
	(statements
		removeFirst;
		yourself) do: [ :each | seq removeNode: each ]
]

{ #category : 'visiting' }
FBDOptimizedMessagesRewriter >> visitBlockNode: block [
	super visitBlockNode: block.
	block body statements ifEmpty: [  ^ self ].
	block body statements last isLiteralNode ifFalse: [ ^self ].
	block body statements last value ifNotNil: [ ^self ].
	block body statements removeLast
]

{ #category : 'visiting' }
FBDOptimizedMessagesRewriter >> visitMessageNode: msgNode [
	"Do not add return statements.
	ifTrue:ifFalse: handling may change the current message node into an ifTrue: , an ifFalse: or an ifNil:ifNotNil: message.
	whileTrue are used to detect to:do: and to: by: do."

	super visitMessageNode: msgNode.
	(self isReconstructed: msgNode)
		ifFalse: [ ^ self ].
	msgNode selector = #ifTrue:ifFalse:
		ifTrue: [ self handleIfTrueIfFalse: msgNode ].
	msgNode selector = #ifNil:ifNotNil:
		ifTrue: [ self handleIfNilIfNotNil: msgNode ].
	msgNode selector = #ifTrue:
		ifTrue: [ self handleIfTrue: msgNode ].
	msgNode selector = #ifFalse:
		ifTrue: [ self handleIfFalse: msgNode ].
	msgNode selector = #whileTrue:
		ifTrue: [ self handleWhileTrue: msgNode ]
]

{ #category : 'visiting' }
FBDOptimizedMessagesRewriter >> visitSequenceNode: seq [
	self analyseSeq: seq .
	super visitSequenceNode: seq.
	(self isLastStatementReturnSelf: seq) ifTrue: [ seq statements removeLast ]
]
