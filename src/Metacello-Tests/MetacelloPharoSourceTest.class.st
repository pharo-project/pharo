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

	| repository |
	MetacelloPlatform current repository: 'github://pharo-project/pharo:abc123/src' is: MCDictionaryRepository new.

	repository := (MetacelloPharoSource description: 'github://pharo-project/pharo:abc123/src') repositoryFor:
		              (MetacelloRepositorySpec description: MetacelloPharoSource repositoryDescription).

	self assert: repository class equals: MCGitHubRepository.
	self assert: repository description equals: 'github://pharo-project/pharo:abc123/src'
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testAScriptGivesThePharoSourceToItsEngine [

	| engine |
	engine := MetacelloScriptEngine new.
	engine options at: #pharoSource put: (MetacelloPharoSource description: 'tonel://somewhere').

	self assert: engine pharoSource description equals: 'tonel://somewhere'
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
MetacelloPharoSourceTest >> testTheLoaderTakesThePharoSourceOfItsScript [

	| engine |
	engine := MetacelloScriptEngine new.
	engine options at: #pharoSource put: (MetacelloPharoSource description: 'tonel://somewhere').

	self assert: engine loader pharoSource description equals: 'tonel://somewhere'
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testThePharoSourceCreatesItsRepositoryForPharoDescriptions [

	| repository |
	repository := MCDictionaryRepository new.
	MetacelloPlatform current repository: 'tonel://somewhere' is: repository.

	self
		assert: ((MetacelloPharoSource description: 'tonel://somewhere') repositoryFor:
			 (MetacelloRepositorySpec description: MetacelloPharoSource repositoryDescription))
		identicalTo: repository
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
MetacelloPharoSourceTest >> testThePharoSourceLeavesOtherDescriptionsToThePlatform [

	| repository |
	repository := MCDictionaryRepository new.
	MetacelloPlatform current repository: 'http://elsewhere.com' is: repository.

	self
		assert: ((MetacelloPharoSource description: 'tonel://somewhere') repositoryFor:
			 (MetacelloRepositorySpec description: 'http://elsewhere.com'))
		identicalTo: repository
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testThePlatformNeedsThePharoSourceToCreatePharoRepositories [

	self
		should: [
		MetacelloTestPlatform new createRepository: (MetacelloRepositorySpec description: MetacelloPharoSource repositoryDescription) ]
		raise: MetacelloError
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testTheResolverOfTheOptionsTakesThePharoSourceOfItsScript [

	| engine resolver |
	resolver := MetacelloInteractiveResolver new.
	engine := MetacelloScriptEngine new.
	engine options
		at: #pharoSource put: (MetacelloPharoSource description: 'tonel://somewhere');
		at: #resolver put: resolver.

	self assert: engine resolver identicalTo: resolver.
	self assert: resolver pharoSource description equals: 'tonel://somewhere'
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testTheResolverTakesThePharoSourceOfItsScript [

	| engine |
	engine := MetacelloScriptEngine new.
	engine options at: #pharoSource put: (MetacelloPharoSource description: 'tonel://somewhere').

	self assert: engine resolver pharoSource description equals: 'tonel://somewhere'
]

{ #category : 'tests' }
MetacelloPharoSourceTest >> testWithoutPharoSourceAScriptTakesTheImageOne [

	self
		assert: MetacelloScriptEngine new pharoSource description
		equals: (MetacelloPharoSource descriptionForVersion: SystemVersion current)
]
