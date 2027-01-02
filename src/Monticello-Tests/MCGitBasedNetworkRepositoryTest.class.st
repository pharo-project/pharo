Class {
	#name : 'MCGitBasedNetworkRepositoryTest',
	#superclass : 'TestCase',
	#category : 'Monticello-Tests-Metacello',
	#package : 'Monticello-Tests',
	#tag : 'Metacello'
}

{ #category : 'tests' }
MCGitBasedNetworkRepositoryTest >> testADescriptionWithAVersionNamesIt [

	| repository |
	repository := MCGitHubRepository location: 'github://owner/project:feature\/one/src'.
	self assert: repository projectVersion equals: 'feature/one'.
	self assert: repository commitish equals: 'feature/one'.
	self assert: repository description equals: 'github://owner/project:feature\/one/src'
]

{ #category : 'tests' }
MCGitBasedNetworkRepositoryTest >> testADescriptionWithoutVersionIsAtTheDefaultBranch [

	#( 'github://owner/project/src' 'github://owner/project:/src' ) do: [ :description |
			| repository |
			repository := MCGitHubRepository location: description.
			self assert: repository projectVersion isNil.
			self assert: repository commitish equals: 'HEAD'.
			self assert: repository description equals: 'github://owner/project/src' ]
]

{ #category : 'tests' }
MCGitBasedNetworkRepositoryTest >> testTempFileFor [
	"This should be enough to ensure that https://github.com/dalehenrich/metacello-work/issues/405 doesn't happen again"

	| tempFilePath |
	tempFilePath := MCGitBasedNetworkRepository tempFileFor: 'xxx' suffix: '.test'
]
