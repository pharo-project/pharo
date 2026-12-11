"
Checks for any unary ""accessing"" methods without explicit return statements.
"
Class {
	#name : 'ReUnaryAccessingMethodWithoutReturnRule',
	#superclass : 'ReAbstractRule',
	#category : 'General-Rules-Potential Bugs',
	#package : 'General-Rules',
	#tag : 'Potential Bugs'
}

{ #category : 'testing - interest' }
ReUnaryAccessingMethodWithoutReturnRule class >> checksMethod [
	^ true
]

{ #category : 'accessing' }
ReUnaryAccessingMethodWithoutReturnRule class >> groupSelector [

	^ #potentialBugsGroup
]

{ #category : 'accessing' }
ReUnaryAccessingMethodWithoutReturnRule class >> ruleName [
	^ 'Unary "accessing" method without explicit return'
]

{ #category : 'manifest' }
ReUnaryAccessingMethodWithoutReturnRule class >> uniqueIdentifierName [

	^ 'UnaryAccessingMethodWithoutReturnRule'
]

{ #category : 'running' }
ReUnaryAccessingMethodWithoutReturnRule >> basicCheck: aMethod [

	(aMethod numArgs > 0 or: [ aMethod isAbstract ]) ifTrue: [ ^ false ].
	(aMethod protocolName beginsWith: 'accessing') ifFalse: [ ^ false ].
	(aMethod selector = #initialize) ifTrue: [ ^ false ].
	^ aMethod ast withAllChildren noneSatisfy: [ :each | each isReturn ]
]
