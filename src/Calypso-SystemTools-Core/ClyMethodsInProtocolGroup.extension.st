Extension { #name : 'ClyMethodsInProtocolGroup' }

{ #category : '*Calypso-SystemTools-Core' }
ClyMethodsInProtocolGroup class >> calypsoSystemToolsCoreCommandsIn: aCommandMap [

	<calypsoCommands>
	aCommandMap tableDecorators add: ClyClassSideLinkTableDecorator
]

{ #category : '*Calypso-SystemTools-Core' }
ClyMethodsInProtocolGroup >> decorateTableCell: aRowDecoration of: groupItem [
	| myName |
	super decorateTableCell: aRowDecoration of: groupItem.
	myName := name asLowercase.
	(myName beginsWith: 'private') ifTrue: [
		^aRowDecoration definitionIcon: #protocolPrivate ].

	(#('initial' 'class initial' 'releaz' 'releas' 'finali')
		anySatisfy: [ :each | myName beginsWith: each ])
			ifTrue: [ aRowDecoration definitionIcon: #protocolProtected]
]
