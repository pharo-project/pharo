"
I test how `MetacelloMVSResolver` finds a project named without a repository: `Foo` v1.0.0 asks for `Bar` by its name only. In order: the version the image has installed, then the repository of `Foo` at v1.0.0 when it holds `BaselineOfBar`, then the Pharo version (`pharo://`), taken as it is, like a project in dev mode.

The baselines are given to a `MetacelloMVSRecordedRepositorySource`, and the Pharo version is an empty repository given to the test platform, so nothing is fetched.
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
	"Where Bar is selected from: its repository at its version, or the description of the Pharo version"

	^ (aResolution buildList at: 'Bar') repositoryDescription
]

{ #category : 'helpers' }
MetacelloMVSBareNameTest >> pharoVersionHoldsBar [

	source readFrom: MetacelloPharoVersion repositoryDescription baseline: (MetacelloBaselineDefinitions
		 baselineClassNamed: 'BaselineOfBar'
		 method: self barBaseline
		 repository: MetacelloPharoVersion repositoryDescription)
]

{ #category : 'helpers' }
MetacelloMVSBareNameTest >> resolveFoo [

	^ self resolverInstalling: #(  ) resolve: 'github://acme/Foo:v1.0.0'
]

{ #category : 'helpers' }
MetacelloMVSBareNameTest >> resolverInstalling: someProjectSpecs resolve: aDescription [

	^ (MetacelloMVSResolver on: graph source: source)
		  pharoVersion: (MetacelloPharoVersion description: 'tonel://pharo-version');
		  registry: (self registryInstalling: someProjectSpecs);
		  resolve: aDescription project: 'Foo'
]

{ #category : 'running' }
MetacelloMVSBareNameTest >> setUp [

	super setUp.
	MetacelloPlatform current repository: 'tonel://pharo-version' is: MCDictionaryRepository new.
	source := MetacelloMVSRecordedRepositorySource new.
	source
		repository: 'github://acme/Foo'
		version: 'v1.0.0'
		project: 'Foo'
		baseline: 'baseline: spec
		<baseline>
		spec for: #common do: [
			spec baseline: ''Bar''.
			spec package: ''Foo-Core'' with: [ spec requires: #( ''Bar'' ) ] ]'.
	graph := MetacelloMVSGraph new
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareNameInAnUnreadableSiblingIsAnError [
	"The repository of Foo cannot be read for Bar: the search cannot say Bar is not there, so it does not go on to the Pharo version"

	| resolution |
	self pharoVersionHoldsBar.
	source
		repository: 'github://acme/Foo'
		at: 'v1.0.0'
		unreadable: #( #( #repositoryFailure #error 'github://acme/Foo: network down' ) ).

	resolution := self resolveFoo.

	self deny: resolution resolves.
	self assert: (resolution errors collect: [ :each | each kind ]) asArray equals: #( #repositoryFailure )
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareNameMissingFromItsRequesterTakesThePharoVersion [

	| resolution |
	self pharoVersionHoldsBar.

	resolution := self resolveFoo.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: MetacelloPharoVersion repositoryDescription
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareNameNobodyHasIsAnError [

	| resolution |
	resolution := self resolveFoo.

	self assert: (resolution errors collect: [ :each | each kind ]) asArray equals: #( #unknownProject ).
	self assert: resolution errors first text equals: 'Unknown project Bar: neither the registry nor the Pharo version have it'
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
		              { (graph specFor: 'github://acme/Bar:v1.2.0' project: 'Bar' loads: #(  )) }
		              resolve: 'github://acme/Foo:v1.0.0'.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: 'github://acme/Bar:v1.2.0'
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testABareRootTakesThePharoVersion [

	| resolution |
	self pharoVersionHoldsBar.

	resolution := (MetacelloMVSResolver on: graph source: source)
		              registry: MetacelloProjectRegistry new;
		              resolveRoots: { ((MetacelloProjectSpec project: MetacelloProject new)
			               name: 'Bar';
			               className: 'BaselineOfBar';
			               loads: #(  );
			               yourself) }.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: MetacelloPharoVersion repositoryDescription
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testAProjectInstalledFromThePharoVersionIsKept [
	"Registered as coming from the Pharo version: it is the one asked for, nothing to compare"

	| resolution |
	self pharoVersionHoldsBar.

	resolution := self
		              resolverInstalling:
		              { (graph specFor: MetacelloPharoVersion repositoryDescription project: 'Bar' loads: #(  )) }
		              resolve: 'github://acme/Foo:v1.0.0'.

	self assert: resolution resolves.
	self assert: (self barIn: resolution) equals: MetacelloPharoVersion repositoryDescription
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testTwoBareNamesAskingTheSameGroupsAreBothSelected [

	| resolution |
	source
		repository: 'github://acme/Foo'
		version: 'v2.0.0'
		project: 'Foo'
		baseline: 'baseline: spec
		<baseline>
		spec for: #common do: [
			spec baseline: ''Bar''.
			spec baseline: ''Baz''.
			spec package: ''Foo-Core'' with: [ spec requires: #( ''Bar'' ''Baz'' ) ] ]'.
	#( 'Bar' 'Baz' ) do: [ :each |
		source
			repository: 'github://acme/Foo'
			version: 'v2.0.0'
			project: each
			baseline: self barBaseline ].

	resolution := self resolverInstalling: #(  ) resolve: 'github://acme/Foo:v2.0.0'.

	self assert: resolution resolves.
	self assertCollection: resolution buildList keys hasSameElements: #( 'Foo' 'Bar' 'Baz' )
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testTheReportSaysWhichBareNameIsUnknown [

	self assert:
		(self resolveFoo verboseReport includesSubstring: 'Unknown project Bar: neither the registry nor the Pharo version have it')
]

{ #category : 'tests' }
MetacelloMVSBareNameTest >> testTheResolverCreatesRepositoriesThroughItsSource [

	| repository resolver |
	repository := MCDictionaryRepository new.
	MetacelloPlatform current repository: 'tonel://elsewhere' is: repository.
	resolver := MetacelloMVSResolver source: MetacelloRepositorySource new.
	resolver pharoVersion: (MetacelloPharoVersion description: 'tonel://elsewhere').

	self assert: (resolver source repositoryAt: MetacelloPharoVersion repositoryDescription) identicalTo: repository
]
