"
I test `MetacelloPharoVersion`: its default, the commit of the image on GitHub, and how `MetacelloPlatform` creates the repository of `pharo://` from it. Repositories are given to a `MetacelloTestPlatform`, so nothing is fetched.
"
Class {
	#name : 'MetacelloPharoVersionTest',
	#superclass : 'MetacelloTestCase',
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'tests' }
MetacelloPharoVersionTest >> testAPharoVersionOnGitHubIsAlwaysDownloaded [
	"Never cloned, even by a platform that clones github:// repositories, such as Iceberg's"

	| repository |
	MetacelloPlatform current repository: 'github://pharo-project/pharo:abc123/src' is: MCDictionaryRepository new.

	repository := (MetacelloPharoVersion description: 'github://pharo-project/pharo:abc123/src') repository.

	self assert: repository class equals: MCGitHubRepository.
	self assert: repository description equals: 'github://pharo-project/pharo:abc123/src'
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testAResolverCreatesOtherRepositoriesWithThePlatform [

	| repository |
	repository := MCDictionaryRepository new.
	MetacelloPlatform current repository: 'http://elsewhere.com' is: repository.

	self
		assert: ((MetacelloInteractiveResolver new pharoVersion: (MetacelloPharoVersion description: 'tonel://somewhere'); yourself)
			 repositoryFor: (MetacelloRepositorySpec description: 'http://elsewhere.com'))
		identicalTo: repository
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testAResolverCreatesPharoRepositoriesFromItsPharoVersion [

	| repository |
	repository := MCDictionaryRepository new.
	MetacelloPlatform current repository: 'tonel://somewhere' is: repository.

	self
		assert: ((MetacelloInteractiveResolver new pharoVersion: (MetacelloPharoVersion description: 'tonel://somewhere'); yourself)
			 repositoryFor: (MetacelloRepositorySpec description: MetacelloPharoVersion repositoryDescription))
		identicalTo: repository
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testAScriptGivesThePharoVersionToItsEngine [

	| engine |
	engine := MetacelloScriptEngine new.
	engine pharoVersion: (MetacelloPharoVersion description: 'tonel://somewhere').

	self assert: engine pharoVersion description equals: 'tonel://somewhere'
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testAnImageWithoutCommitHasNoPharoVersion [

	self
		should: [ MetacelloPharoVersion descriptionForVersion: SystemVersion new ]
		raise: MetacelloError
		withExceptionDo: [ :error | self assert: (error messageText includesSubstring: '--pharo-version') ]
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testPharoVersionDescriptionsHaveTheirOwnType [

	self assert: (MetacelloPlatform current extractTypeFromDescription: MetacelloPharoVersion repositoryDescription) equals: 'pharo'
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testTheLoaderTakesTheResolverOfItsScript [
	"The resolver creates the repositories the loader loads from"

	| engine resolver |
	resolver := MetacelloInteractiveResolver new.
	engine := MetacelloScriptEngine new.
	engine resolver: resolver.

	self assert: engine loader resolver identicalTo: resolver
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testThePharoVersionIsTheImageCommitOnGitHub [

	self
		assert: (MetacelloPharoVersion descriptionForVersion: (SystemVersion new
			  commitHash: 'abc123';
			  yourself))
		equals: 'github://pharo-project/pharo:abc123/src'
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testTheResolverOfTheOptionsTakesThePharoVersionOfItsScript [

	| engine resolver |
	resolver := MetacelloInteractiveResolver new.
	engine := MetacelloScriptEngine new.
	engine
		pharoVersion: (MetacelloPharoVersion description: 'tonel://somewhere');
		resolver: resolver.

	self assert: engine resolver identicalTo: resolver.
	self assert: resolver pharoVersion description equals: 'tonel://somewhere'
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testTheResolverTakesThePharoVersionOfItsScript [

	| engine |
	engine := MetacelloScriptEngine new.
	engine pharoVersion: (MetacelloPharoVersion description: 'tonel://somewhere').

	self assert: engine resolver pharoVersion description equals: 'tonel://somewhere'
]

{ #category : 'tests' }
MetacelloPharoVersionTest >> testWithoutPharoVersionAScriptTakesTheImageOne [

	self
		assert: MetacelloScriptEngine new pharoVersion description
		equals: (MetacelloPharoVersion descriptionForVersion: SystemVersion current)
]
