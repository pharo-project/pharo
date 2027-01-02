Class {
	#name : 'MCGitBasedNetworkRepositoryTest',
	#superclass : 'TestCase',
	#category : 'Monticello-Tests-Metacello',
	#package : 'Monticello-Tests',
	#tag : 'Metacello'
}

{ #category : 'tests' }
MCGitBasedNetworkRepositoryTest >> testDownloadJSONUsesStrictJSONAndRejectsPolymorphicSTON [
	ZnServer withOSAssignedPortDo: [ :server |
		| repo parsed |
		server onRequestRespond: [ :request |
			request uri lastPathSegment = 'tags'
				ifTrue: [ ZnResponse ok: (ZnEntity json: '[{"name":"v1.0.0"}]') ]
				ifFalse: [ ZnResponse ok: (ZnEntity json: 'Point[1,2]') ] ].
		repo := MCGitHubRepository basicNew.
		parsed := repo
			downloadJSON: (server localUrl addPathSegment: 'tags'; yourself)
			username: nil
			pass: nil.
		self assert: parsed size equals: 1.
		self assert: (parsed first at: 'name') equals: 'v1.0.0'.
		self
			should: [
				repo
					downloadJSON: (server localUrl addPathSegment: 'evil'; yourself)
					username: nil
					pass: nil ]
			raise: STONReaderError ]
]

{ #category : 'tests' }
MCGitBasedNetworkRepositoryTest >> testTempFileFor [
	"This should be enough to ensure that https://github.com/dalehenrich/metacello-work/issues/405 doesn't happen again"

	| tempFilePath |
	tempFilePath := MCGitBasedNetworkRepository tempFileFor: 'xxx' suffix: '.test'
]
