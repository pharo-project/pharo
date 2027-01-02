"
I test MCSmalltalkhubRepository with a server of my own on localhost. It serves one version from memory, and stops when the test ends
"
Class {
	#name : 'MCSmalltalkhubRepositoryTest',
	#superclass : 'MCTestCase',
	#category : 'Monticello-Tests-Repository',
	#package : 'Monticello-Tests',
	#tag : 'Repository'
}

{ #category : 'tests' }
MCSmalltalkhubRepositoryTest >> testVersionFromFileNamed [

	| version file paths |
	version := self mockVersion.
	file := ByteArray streamContents: [ :stream | version fileOutOn: stream ].
	paths := OrderedCollection new.
	ZnServer withOSAssignedPortDo: [ :server |
			| found |
			server onRequestRespond: [ :request |
					paths add: request uri pathPrintString.
					ZnResponse ok: (ZnEntity bytes: file) ].
			found := (MCSmalltalkhubTestRepository server: server localUrl) versionFromFileNamed: 'Mocks-me.1.mcz'.
			self assert: found info id equals: version info id ].
	self assert: paths asArray equals: #( '/mc/Pharo/Pharo10/main/Mocks-me.1.mcz' )
]
