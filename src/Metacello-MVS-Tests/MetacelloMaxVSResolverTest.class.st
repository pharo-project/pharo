"
I test what `MetacelloMaxVSResolver` selects: the latest release of the major asked, read once, on graphs written by hand. I reuse the helpers of `MetacelloMVSResolverTest`, but not its tests: they check what minimal version selection selects.
"
Class {
	#name : 'MetacelloMaxVSResolverTest',
	#superclass : 'MetacelloMVSResolverTest',
	#category : 'Metacello-MVS-Tests',
	#package : 'Metacello-MVS-Tests'
}

{ #category : 'testing' }
MetacelloMaxVSResolverTest class >> shouldInheritSelectors [
	"The tests of my superclass check minimal version selection; I keep only its helpers"

	^ false
]

{ #category : 'running' }
MetacelloMaxVSResolverTest >> resolve: aRootNameAndRef [

	^ (MetacelloMaxVSResolver on: graph source: source) resolve: (self repo: aRootNameAndRef) project: (aRootNameAndRef copyUpTo: $:)
]

{ #category : 'tests' }
MetacelloMaxVSResolverTest >> testAFloatingVersionIsAMinimumWithAWarning [
	"Read as v1.6.0, the floating version selects the latest release of the major"

	| report |
	self versions: #( 'v1.0.0' ) of: 'root'.
	self versions: #( 'v1.5.0' 'v1.6.0' 'v1.6.1' 'v1.6.x' ) of: 'dictionary'.
	self version: 'v1.0.0' of: 'root' requires: #( 'dictionary:v1.6.x' ).
	self version: 'v1.6.1' of: 'dictionary' requires: #(  ).
	report := self resolve: 'root:v1.0.0'.
	self assert: report resolves.
	self
		assert: (report descriptionOf: report warnings first)
		equals: (String lf join: #( 'dictionary v1.6.x, read as the minimum v1.6.0' 'Required by: root v1.0.0' )).
	self assert: (self selected: 'dictionary' in: report buildList) equals: 'v1.6.1'
]

{ #category : 'tests' }
MetacelloMaxVSResolverTest >> testAHigherMinimumIsMetByTheLatestRelease [

	| report |
	self versions: #( 'v1.0.0' ) of: 'a'.
	self versions: #( 'v1.0.0' ) of: 'c'.
	self versions: #( 'v1.2.0' 'v1.3.0' 'v1.5.0' ) of: 'b'.
	self version: 'v1.0.0' of: 'a' requires: #( 'b:v1.2.0' 'c:v1.0.0' ).
	self version: 'v1.0.0' of: 'c' requires: #( 'b:v1.3.0' ).
	self version: 'v1.5.0' of: 'b' requires: #(  ).
	report := self resolve: 'a:v1.0.0'.
	self assert: report resolves.
	self assert: (self selected: 'b' in: report buildList) equals: 'v1.5.0'
]

{ #category : 'tests' }
MetacelloMaxVSResolverTest >> testAMinimumAboveTheLatestReleaseIsAMissingVersion [
	"B is selected at v1.2.0 first; the minimum v1.3.0 asked later has no release"

	self versions: #( 'v1.0.0' ) of: 'a'.
	self versions: #( 'v1.0.0' ) of: 'c'.
	self versions: #( 'v1.0.0' 'v1.2.0' ) of: 'b'.
	self version: 'v1.0.0' of: 'a' requires: #( 'b:v1.0.0' 'c:v1.0.0' ).
	self version: 'v1.0.0' of: 'c' requires: #( 'b:v1.3.0' ).
	self version: 'v1.2.0' of: 'b' requires: #(  ).
	self assert: ((self resolve: 'a:v1.0.0') errors anySatisfy: [ :each | each kind = #missingVersion ])
]

{ #category : 'tests' }
MetacelloMaxVSResolverTest >> testAVersionNotSelectedIsNeverRead [
	"D 1.3, the minimum b asks, is never selected, so f, which only D 1.3 requires, is not required: even when unused projects are kept"

	| buildList |
	self givenADependencyOfAVersionNotSelected.
	buildList := ((MetacelloMaxVSResolver on: graph source: source)
		              dropUnused: false;
		              resolve: (self repo: 'a:v1.0.0') project: 'a') buildList.
	self
		assert: (self selected: 'd' in: buildList) equals: 'v1.4.0';
		deny: (buildList includesKey: 'f')
]

{ #category : 'tests' }
MetacelloMaxVSResolverTest >> testAPatternSelectsTheLatestReleaseOfItsMajor [

	| report |
	self versions: #( 'v1.0.0' ) of: 'root'.
	self versions: #( 'v1.0.0' 'v1.6.0' 'v2.0.0' ) of: 'dictionary'.
	self version: 'v1.0.0' of: 'root' requires: #( 'dictionary:v1.*' ).
	self version: 'v1.6.0' of: 'dictionary' requires: #(  ).
	report := self resolve: 'root:v1.0.0'.
	self assert: report resolves.
	self assert: (self selected: 'dictionary' in: report buildList) equals: 'v1.6.0'
]

{ #category : 'tests' }
MetacelloMaxVSResolverTest >> testAnotherMajorIsAnError [

	self versions: #( 'v1.0.0' ) of: 'a'.
	self versions: #( 'v1.0.0' ) of: 'c'.
	self versions: #( 'v1.0.0' 'v2.0.0' ) of: 'b'.
	self version: 'v1.0.0' of: 'a' requires: #( 'b:v1.0.0' 'c:v1.0.0' ).
	self version: 'v1.0.0' of: 'c' requires: #( 'b:v2.0.0' ).
	self version: 'v1.0.0' of: 'b' requires: #(  ).
	self version: 'v2.0.0' of: 'b' requires: #(  ).
	self assert: ((self resolve: 'a:v1.0.0') errors anySatisfy: [ :each | each kind = #majorConflict ])
]

{ #category : 'tests' }
MetacelloMaxVSResolverTest >> testPrereleasesOnlyWhenRequired [
	"A prerelease is a candidate only when it is the minimum itself, and even then a later release of the major is selected"

	| buildList |
	self versions: #( 'v1.0.0' ) of: 'a'.
	self versions: #( 'v1.0.0' 'v1.1.0-rc1' 'v1.1.0' 'v1.2.0-rc1' ) of: 'b'.
	self version: 'v1.0.0' of: 'a' requires: #( 'b:v1.0.1' ).
	self version: 'v1.1.0' of: 'b' requires: #(  ).
	buildList := (self resolve: 'a:v1.0.0') buildList.
	self assert: (self selected: 'b' in: buildList) equals: 'v1.1.0'.
	self version: 'v1.0.0' of: 'a' requires: #( 'b:v1.1.0-rc1' ).
	buildList := (self resolve: 'a:v1.0.0') buildList.
	self assert: (self selected: 'b' in: buildList) equals: 'v1.1.0'
]

{ #category : 'tests' }
MetacelloMaxVSResolverTest >> testSelectsTheLatestReleaseOfTheMajor [
	"Only B 1.4.0 has a baseline: B 1.2.0, the minimum, is never read"

	self versions: #( 'v1.0.0' ) of: 'a'.
	self versions: #( 'v1.2.0' 'v1.4.0' 'v2.0.0' ) of: 'b'.
	self version: 'v1.0.0' of: 'a' requires: #( 'b:v1.2.0' ).
	self version: 'v1.4.0' of: 'b' requires: #(  ).
	self assert: (self selected: 'b' in: (self resolve: 'a:v1.0.0') buildList) equals: 'v1.4.0'
]
