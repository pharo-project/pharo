Extension { #name : 'Metacello' }

{ #category : '*Deprecated15' }
Metacello >> onDowngrade: aBlock [
	"Nothing signals a downgrade any more: a load that changes the version of a registered project signals a conflict"

	self deprecated: 'Use onConflict:' in: #Pharo15
]

{ #category : '*Deprecated15' }
Metacello >> onDowngradeUseIncoming [
	"Nothing signals a downgrade any more: a load that changes the version of a registered project signals a conflict"

	self deprecated: 'Use onConflictUseIncoming' in: #Pharo15
]

{ #category : '*Deprecated15' }
Metacello >> onDowngradeUseIncoming: projectNames [
	"Nothing signals a downgrade any more: a load that changes the version of a registered project signals a conflict"

	self deprecated: 'Use onConflictUseIncoming:useLoaded:' in: #Pharo15
]
