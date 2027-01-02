"
A mock of the context of a method editor, where a node is selected, for testing commands
"
Class {
	#name : 'SycMockSourceCodeContext',
	#superclass : 'Object',
	#instVars : [
		'lastSelectedSourceNode'
	],
	#category : 'SystemCommands-MethodCommands-Tests-TestData',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'TestData'
}

{ #category : 'instance creation' }
SycMockSourceCodeContext class >> selectedNode: aNode [

	^ self new
		  lastSelectedSourceNode: aNode;
		  yourself
]

{ #category : 'testing' }
SycMockSourceCodeContext >> isArgOrTempVariableSelected [

	^ lastSelectedSourceNode isTempVariable or: [ lastSelectedSourceNode isArgumentVariable ]
]

{ #category : 'testing' }
SycMockSourceCodeContext >> isTempVariableSelected [

	^ lastSelectedSourceNode isTempVariable
]

{ #category : 'accessing' }
SycMockSourceCodeContext >> lastSelectedSourceNode [

	^ lastSelectedSourceNode
]

{ #category : 'accessing' }
SycMockSourceCodeContext >> lastSelectedSourceNode: aNode [

	lastSelectedSourceNode := aNode
]
