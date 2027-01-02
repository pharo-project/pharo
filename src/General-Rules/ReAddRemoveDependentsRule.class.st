"
Check that the number of addDependent: message sends in a class is less than or equal to the number of removeDependent: messages. If there are more addDependent: messages that may signify that some dependents are not being released, which may lead to memory leaks.
"
Class {
	#name : 'ReAddRemoveDependentsRule',
	#superclass : 'ReAbstractRule',
	#category : 'General-Rules-Potential Bugs',
	#package : 'General-Rules',
	#tag : 'Potential Bugs'
}

{ #category : 'testing - interest' }
ReAddRemoveDependentsRule class >> checksClass [
	^ true
]

{ #category : 'accessing' }
ReAddRemoveDependentsRule class >> groupSelector [

	^ #potentialBugsGroup
]

{ #category : 'accessing' }
ReAddRemoveDependentsRule class >> ruleName [
	^ 'Number of addDependent: messages > removeDependent:'
]

{ #category : 'manifest' }
ReAddRemoveDependentsRule class >> uniqueIdentifierName [
	"This number should be unique and should change only when the rule completely change semantics"

	^'AddRemoveDependentsRule'
]

{ #category : 'running' }
ReAddRemoveDependentsRule >> basicCheck: aClass [
	| methods addSends removeSends |
	addSends := 0.
	removeSends := 0.
	methods := (aClass whichMethodsReferTo: #addDependent:) asSet, (aClass whichMethodsReferTo: #removeDependent:).

	methods do: [ :method | | messages |
			messages := method ast withAllChildren select: [ :each | each isMessage ].
				addSends := addSends + (messages count: [ :each | each selector == #addDependent:]).
				removeSends := removeSends + (messages count: [ :each | each selector == #removeDependent:])].
	^ addSends > removeSends
]
