Extension { #name : 'ZnUrlTest' }

{ #category : '*Zinc-Tests' }
ZnUrlTest >> testRetrieveContents [

	ZnServer withOSAssignedPortDo: [ :server |
		| numbers |
		server onRequestRespond: [ :request |
			request uri pathSegments asArray = #( 'numbers.txt' )
				ifTrue: [ ZnResponse ok: (ZnEntity text: '1' , String lf , '2' , String lf , '3' , String lf) ]
				ifFalse: [ ZnResponse notFound: request uri ] ].
		numbers := (server localUrl / 'numbers.txt') retrieveContents.
		numbers := numbers lines collect: [ :each | each asInteger ].
		self assert: (numbers allSatisfy: [ :each | each isInteger ]).
		self should: [ (server localUrl / 'numbers-wrong.txt') retrieveContents ] raise: Error ]
]

{ #category : '*Zinc-Tests' }
ZnUrlTest >> testSaveContentsToFile [

	ZnServer withOSAssignedPortDo: [ :server |
		| url target result numbers |
		server onRequestRespond: [ :request |
			request uri pathSegments asArray = #( 'numbers.txt' )
				ifTrue: [ ZnResponse ok: (ZnEntity text: '1' , String lf , '2' , String lf , '3' , String lf) ]
				ifFalse: [ ZnResponse notFound: request uri ] ].
		url := server localUrl / 'numbers.txt'.
		target := Path * 'numbers.txt'.
		ZnFileSystemUtils deleteIfExists: target.
		[
		result := url saveContentsToFile: target.
		self assert: result exists.
		numbers := result readStreamDo: [ :in | in upToEnd ].
		numbers := numbers lines collect: [ :each | each asInteger ].
		self assert: (numbers allSatisfy: [ :each | each isInteger ]) ]
			ensure: [ ZnFileSystemUtils deleteIfExists: target ] ]
]
