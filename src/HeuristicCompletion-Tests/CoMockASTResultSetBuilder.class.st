"
I am a mock used to simlify testing.
	
A mock is an object that simulates the behavior of a real object or component in a controlled manner. It is used in unit testing to isolate the code being tested from its dependencies, allowing the code to be tested in isolation.
"
Class {
	#name : 'CoMockASTResultSetBuilder',
	#superclass : 'CoASTResultSetBuilder',
	#instVars : [
		'heuristic'
	],
	#category : 'HeuristicCompletion-Tests-Mocks',
	#package : 'HeuristicCompletion-Tests',
	#tag : 'Mocks'
}

{ #category : 'accessing' }
CoMockASTResultSetBuilder >> heuristic [

	^ heuristic
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitArrayNode: anArrayNode [

	heuristic := #array.
	^ super visitArrayNode: anArrayNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitAssignmentNode: aAssignmentNode [

	heuristic := #assignment.
	^ super visitAssignmentNode: aAssignmentNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitBlockNode: aNode [

	heuristic := #block.
	^ super visitBlockNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitCascadeNode: aCascadeNode [

	heuristic := #cascade.
	^ super visitCascadeNode: aCascadeNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitLiteralArrayNode: aNode [

	heuristic := #literalArray.
	^ super visitLiteralArrayNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitLiteralValueNode: aNode [

	heuristic := #literal.
	^ super visitLiteralValueNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitMessageNode: aNode [

	heuristic := #message.
	^ super visitMessageNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitMethodNode: aNode [

	heuristic := #method.
	^ super visitMethodNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitParseErrorNode: aNode [

	heuristic := #error.
	^ super visitParseErrorNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitPragmaNode: aPragmaNode [

	heuristic := #pragma.
	^ super visitPragmaNode: aPragmaNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitReturnNode: aNode [

	heuristic := #return.
	^ super visitReturnNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitSequenceNode: aNode [

	heuristic := #sequence.
	^ super visitSequenceNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitThisContextNode: aNode [

	heuristic := #thisContext.
	^ super visitThisContextNode: aNode
]

{ #category : 'visiting' }
CoMockASTResultSetBuilder >> visitVariableNode: aNode [

	heuristic := #variable.
	^ super visitVariableNode: aNode
]
