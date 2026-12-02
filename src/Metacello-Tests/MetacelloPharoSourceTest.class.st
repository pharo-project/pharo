"
I test `MetacelloPharoSource`: its default, the commit of the image on GitHub, and how `MetacelloPlatform` creates the repository of `pharo://` from it. Repositories are given to a `MetacelloTestPlatform`, so nothing is fetched.
"
Class {
	#name : 'MetacelloPharoSourceTest',
	#superclass : 'MetacelloTestCase',
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'tests' }
MetacelloPharoSourceTest >> testAPharoSourceOnGitHubIsAlwaysDownloaded [
	"Never cloned, even by a platform that clones github:// repositories, such as Iceberg's"

	| platform repository |
	platform := MetacelloTestPlatform new.
	platform repository: 'github://pharo-project/pharo:abc123/src' is: MCDictionaryRepository new.

	repository := MetacelloPharoSource
		              value: 'github://pharo-project/pharo:abc123/src'
		              during: [
		              platform createRepository: (MetacelloRepositorySpec description: MetacelloPharoSource repositoryDescription) ].

	self assert: repository class equals: MCGitHubRepository.
	self assert: repository description equals: 'github://pharo-project/pharo:abc123/src'
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testAScriptBindsThePharoSourceItIsGiven [

	| engine |
	engine := MetacelloScriptEngine new.
	engine options at: #pharoSource put: 'tonel://somewhere'.

	self assert: (engine during: [ MetacelloPharoSource value ] keepingRegistry: false) equals: 'tonel://somewhere'
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testAnImageWithoutCommitHasNoPharoSource [

	self
		should: [ MetacelloPharoSource descriptionForVersion: SystemVersion new ]
		raise: MetacelloError
		withExceptionDo: [ :error | self assert: (error messageText includesSubstring: '--pharo-source') ]
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testPharoSourceDescriptionsHaveTheirOwnType [

	self assert: (MetacelloPlatform current extractTypeFromDescription: MetacelloPharoSource repositoryDescription) equals: 'pharo'
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testThePharoSourceIsTheImageCommitOnGitHub [

	self
		assert: (MetacelloPharoSource descriptionForVersion: (SystemVersion new
			  commitHash: 'abc123';
			  yourself))
		equals: 'github://pharo-project/pharo:abc123/src'
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testThePlatformCreatesThePharoSourceItIsGiven [

	| platform repository |
	platform := MetacelloTestPlatform new.
	repository := MCDictionaryRepository new.
	platform repository: 'tonel://somewhere' is: repository.

	self
		assert: (MetacelloPharoSource
			 value: 'tonel://somewhere'
			 during: [ platform createRepository: (MetacelloRepositorySpec description: MetacelloPharoSource repositoryDescription) ])
		identicalTo: repository
]
