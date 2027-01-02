"
I check that a temporary variable can be replaced by the expression assigned to it, without reading a newer value of a variable of that expression.

For example, I am violated by the following code, because `foo` changes between the assignment of `old` and the use of `old`:

```smalltalk
| old |
old := foo.
foo := 0.
^ old
```

I only look at the assignments of the method itself. I do not know if a message sent in between changes an instance variable.
"
Class {
	#name : 'ReVariablesNotReassignedBeforeReadCondition',
	#superclass : 'ReReifiedCondition',
	#instVars : [
		'assignmentNode',
		'definingNode'
	],
	#category : 'Refactoring-Conditions',
	#package : 'Refactoring-Conditions'
}

{ #category : 'accessing' }
ReVariablesNotReassignedBeforeReadCondition >> assignmentNode: anAssignmentNode [

	assignmentNode := anAssignmentNode
]

{ #category : 'checking' }
ReVariablesNotReassignedBeforeReadCondition >> check [

	^ self violators isEmpty
]

{ #category : 'accessing' }
ReVariablesNotReassignedBeforeReadCondition >> definingNode: aDefiningNode [

	definingNode := aDefiningNode
]

{ #category : 'private' }
ReVariablesNotReassignedBeforeReadCondition >> isEvaluatedLater: aNode [
	"Answer whether aNode is in a block, opened after my assignment, that can run several times or at another moment. The position of aNode in the source then does not tell what runs before it."

	^ aNode allParents anySatisfy: [ :each |
		  each isBlock and: [
			  (each isInlined and: [ each isInlinedLoop not ]) not and: [
				  (assignmentNode allParents includes: each) not ] ] ]
]

{ #category : 'displaying' }
ReVariablesNotReassignedBeforeReadCondition >> violationMessageOn: aStream [

	self violators do: [ :each |
			aStream
				nextPutAll: 'Cannot inline ''';
				nextPutAll: assignmentNode variable name;
				nextPutAll: ''': ''';
				nextPutAll: each;
				nextPutAll: ''' is assigned before ''';
				nextPutAll: assignmentNode variable name;
				nextPutAll: ''' is used.' ]
		separatedBy: [ aStream newLine ]
]

{ #category : 'accessing' }
ReVariablesNotReassignedBeforeReadCondition >> violators [
	"Answer the names of the variables of the assigned expression that can change before the temporary is read. An assignment takes effect once its value is known, so I compare where the assignments stop."

	| readNode names laterAssignments |
	readNode := definingNode variableReadNodes
		            detect: [ :each | each name = assignmentNode variable name ]
		            ifNone: [ ^ #(  ) ].
	names := assignmentNode value variableReadNodes collect: [ :each | each name ].
	laterAssignments := definingNode assignmentNodes select: [ :each |
		                    each stop >= assignmentNode stop and: [
			                    (assignmentNode assignmentNodes includes: each) not ] ].
	(self isEvaluatedLater: readNode) ifFalse: [
		laterAssignments := laterAssignments select: [ :each | each stop < readNode start ] ].
	^ (laterAssignments
		   collect: [ :each | each variable name ]
		   thenSelect: [ :each | names includes: each ]) asSet
]
