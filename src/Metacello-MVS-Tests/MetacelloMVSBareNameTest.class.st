"
I test how `MetacelloMVSResolver` finds a project named without a repository: `Foo` v1.0.0 asks for `Bar` by its name only. In order: the version the image has installed, then the repository of `Foo` at v1.0.0 when it holds `BaselineOfBar`, then the Pharo source (`pharo://`), taken as it is, like a project in dev mode.

The baselines are given to a `MetacelloMVSRecordedSource`, and the Pharo source is an empty repository given to the test platform, so nothing is fetched.
"
Class {
	#name : 'MetacelloMVSBareNameTest',
	#superclass : 'MetacelloTestCase',
	#instVars : [
		'source',
		'graph'
	],
	#category : 'Metacello-MVS-Tests',
	#package : 'Metacello-MVS-Tests'
}

{ #category : 'helpers' }
MetacelloMVSBareNameTest >> barBaseline [

	^ 'baseline: spec
	<baseline>
	spec for: #common do: [ spec package: ''Bar-Core'' ]'
]

{ #category : 'helpers' }
MetacelloMVSBareNameTest >> barIn: aResolution [
	"Where Bar is selected from: its repository at its version, or the description of the Pharo source"

	^ (aResolution buildList at: 'Bar') repositoryDescription
]

{ #category : 'helpers' }
MetacelloMVSBareNameTest >> pharoSourceHoldsBar [

	source readFrom: MetacelloPharoSource repositoryDescription baseline: (MetacelloMVSBaselineDefinitions
		 baselineClassNamed: 'BaselineOfBar'
		 method: self barBaseline
		 repository: MetacelloPharoSource repositoryDescription)
]

{ #category : 'helpers' }
MetacelloMVSBareNameTest >> resolveFoo [

	^ self resolverInstalling: Dictionary new resolve: 'github://acme/Foo:v1.0.0'
]

{ #category : 'helpers' }
MetacelloMVSBareNameTest >> resolverInstalling: aDictionary resolve: aDescription [

	^ (MetacelloMVSResolver on: graph)
		  pharoSource: (MetacelloPharoSource description: 'tonel://pharo-source');
		  installed: aDictionary;
		  resolve: aDescription project: 'Foo'
]

{ #category : 'running' }
MetacelloMVSBareNameTest >> setUp [

	super setUp.
	MetacelloPlatform current repository: 'tonel://pharo-source' is: MCDictionaryRepository new.
	source := MetacelloMVSRecordedSource new.
	source
		repository: 'github://acme/Foo'
		version: 'v1.0.0'
		project: 'Foo'
		baseline: 'baseline: spec
		<baseline>
		spec for: #common do: [
			spec baseline: ''Bar''.
			spec package: ''Foo-Core'' with: [ spec requires: #( ''Bar'' ) ] ]'.
	graph := MetacelloMVSGraph on: source
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareNameMissingFromItsRequesterTakesThePharoSource [

	| resolution |
	self pharoSourceHoldsBar.

	resolution := self resolveFoo.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: MetacelloPharoSource repositoryDescription
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareNameNobodyHasIsAnError [

	| resolution |
	resolution := self resolveFoo.

	self assert: (resolution errors collect: [ :each | each kind ]) asArray equals: #( #unknownProject ).
	self assert: resolution errors first text equals: 'Unknown project Bar: neither the registry nor the Pharo source have it'
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareNameTakesItsSiblingAtTheVersionOfItsRequester [

	| resolution |
	source
		repository: 'github://acme/Foo'
		version: 'v1.0.0'
		project: 'Bar'
		baseline: self barBaseline.

	resolution := self resolveFoo.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: 'github://acme/Foo:v1.0.0'
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareNameTakesTheInstalledVersion [

	| resolution |
	source
		repository: 'github://acme/Bar'
		version: 'v1.2.0'
		project: 'Bar'
		baseline: self barBaseline.

	resolution := self
		              resolverInstalling:
		              { ('Bar' -> (graph specFor: 'github://acme/Bar:v1.2.0' project: 'Bar' loads: #(  ))) } asDictionary
		              resolve: 'github://acme/Foo:v1.0.0'.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: 'github://acme/Bar:v1.2.0'
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareRootTakesThePharoSource [

	| resolution |
	self pharoSourceHoldsBar.

	resolution := (MetacelloMVSResolver on: graph)
		              installed: Dictionary new;
		              resolveRoots: { ((MetacelloProjectSpec project: MetacelloProject new)
			               name: 'Bar';
			               className: 'BaselineOfBar';
			               loads: #(  );
			               yourself) }.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: MetacelloPharoSource repositoryDescription
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testAProjectInstalledFromThePharoSourceIsKept [
	"Registered as coming from the Pharo source: it is the one asked for, nothing to compare"

	| resolution |
	self pharoSourceHoldsBar.

	resolution := self
		              resolverInstalling:
		              { ('Bar' -> (graph specFor: MetacelloPharoSource repositoryDescription project: 'Bar' loads: #(  ))) }
			              asDictionary
		              resolve: 'github://acme/Foo:v1.0.0'.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: MetacelloPharoSource repositoryDescription
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testAResolverOpensPharoRepositoriesFromItsPharoSource [

	| repository resolver |
	repository := MCDictionaryRepository new.
	MetacelloPlatform current repository: 'tonel://elsewhere' is: repository.
	resolver := MetacelloMVSResolver on: graph.
	resolver pharoSource: (MetacelloPharoSource description: 'tonel://elsewhere').

	self
		assert: (resolver repositoryFor: (MetacelloRepositorySpec description: MetacelloPharoSource repositoryDescription))
		identicalTo: repository
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testTheGraphOpensRepositoriesThroughItsResolver [

	| repository resolver |
	repository := MCDictionaryRepository new.
	MetacelloPlatform current repository: 'tonel://elsewhere' is: repository.
	graph := MetacelloMVSGraph on: MetacelloMVSRepositorySource new.
	resolver := MetacelloMVSResolver on: graph.
	resolver pharoSource: (MetacelloPharoSource description: 'tonel://elsewhere').

	self assert: (graph repositoryAt: MetacelloPharoSource repositoryDescription) identicalTo: repository
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testTheReportSaysWhichBareNameIsUnknown [

	self assert:
		(self resolveFoo verboseReport includesSubstring: 'Unknown project Bar: neither the registry nor the Pharo source have it')
]
