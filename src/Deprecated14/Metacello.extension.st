Extension { #name : 'Metacello' }

{ #category : '*Deprecated14' }
Metacello >> configuration: projectName [

	self
		deprecated: 'ConfigurationOf loading is not supported since Pharo 12. Only Baselines are used now.'
		in: #Pharo14
]

{ #category : '*Deprecated14' }
Metacello >> project: projectName [

	self
		deprecated: 'Projects are not supported anymore. Only Baselines are used now.'
		in: #Pharo14
]

{ #category : '*Deprecated14' }
Metacello >> version: versionString [

	self
		deprecated: 'Configurations are not supported anymore, only baseline can be used as dependencies and project managed with baseline have their version managed by the repositories.'
		in: #Pharo14
]

{ #category : '*Deprecated14' }
Metacello >> onDowngrade: aBlock [
	"Nothing signals a downgrade any more: a load that changes the version of a registered project signals a conflict"

	self deprecated: 'Use onConflict:' on: '12 December 2026' in: #Pharo14
]

{ #category : '*Deprecated14' }
Metacello >> onDowngradeUseIncoming [
	"Nothing signals a downgrade any more: a load that changes the version of a registered project signals a conflict"

	self deprecated: 'Use onConflictUseIncoming' on: '12 December 2026' in: #Pharo14
]

{ #category : '*Deprecated14' }
Metacello >> onDowngradeUseIncoming: projectNames [
	"Nothing signals a downgrade any more: a load that changes the version of a registered project signals a conflict"

	self deprecated: 'Use onConflictUseIncoming:useLoaded:' on: '12 December 2026' in: #Pharo14
]
