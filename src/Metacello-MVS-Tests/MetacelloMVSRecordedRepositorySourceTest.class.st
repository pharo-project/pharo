Class {
	#name : 'MetacelloMVSRecordedRepositorySourceTest',
	#superclass : 'MetacelloMVSProjectVersionTest',
	#category : 'Metacello-MVS-Tests',
	#package : 'Metacello-MVS-Tests'
}

{ #category : 'testing' }
MetacelloMVSRecordedRepositorySourceTest class >> shouldInheritSelectors [

	^ false
]

{ #category : 'helpers' }
MetacelloMVSRecordedRepositorySourceTest >> evaluate: aString [
	"Evaluate aString with the core compiler only (OpalCompiler>>#evaluate: belongs to OpalCompiler-UI, not in Metacello's image)"

	^ (self class compiler
		   isScripting: true;
		   source: aString;
		   compileOrFail) valueWithReceiver: nil
]

{ #category : 'tests' }
MetacelloMVSRecordedRepositorySourceTest >> replayOf: aRootString [
	"Resolve aRootString (github://acme/Name:version, whose project is Name) recording what the source written by hand answers, and answer the recorded source rebuilt from its code"

	| recording |
	recording := MetacelloMVSRecordingRepositorySource new source: source.
	(MetacelloMVSResolver source: recording)
		resolve: aRootString
		project: ((aRootString copyAfterLast: $/) copyUpTo: $:).
	^ self evaluate: recording recorded storeString
]

{ #category : 'tests' }
MetacelloMVSRecordedRepositorySourceTest >> testReplaysAFailingBaseline [

	| replayed projectVersion |
	source repository: 'github://acme/Foo' versions: #( 'v1.0.0' ).
	source
		repository: 'github://acme/Foo'
		at: 'v1.0.0'
		baseline: (MetacelloBaselineDefinitions error: #missingBaseline text: 'github://acme/Foo v1.0.0 has no BaselineOfFoo').
	replayed := self replayOf: 'github://acme/Foo:v1.0.0'.
	projectVersion := (MetacelloMVSResolver source: replayed) projectVersionOf: (self selectionOf: 'github://acme/Foo:v1.0.0' project: 'Foo').
	self assert: (projectVersion findings anySatisfy: [ :each | each isError and: [ each kind = #missingBaseline ] ])
]

{ #category : 'tests' }
MetacelloMVSRecordedRepositorySourceTest >> testReplaysTheResolution [

	| replayed report |
	source
		repository: 'github://acme/Foo'
		version: 'v1.0.0'
		project: 'Foo'
		baseline: (self baselineRequiring: { ('Bar' -> 'github://acme/Bar:v1.1.x') }).
	source
		repository: 'github://acme/Bar'
		version: 'v1.1.0'
		project: 'Bar'
		baseline: (self baselineRequiring: #(  )).
	source
		repository: 'github://acme/Bar'
		version: 'v1.2.0'
		project: 'Bar'
		baseline: (self baselineRequiring: #(  )).
	source repository: 'github://acme/Bar' dates: { ('v1.1.0' -> (DateAndTime year: 2020 month: 1 day: 1)) } asDictionary.
	replayed := self replayOf: 'github://acme/Foo:v1.0.0'.
	report := (MetacelloMVSResolver source: replayed) resolve: 'github://acme/Foo:v1.0.0' project: 'Foo'.
	self assert: report errors isEmpty.
	self assert: (report warnings anySatisfy: [ :each | each kind = #floatingVersion ]).
	self assert: report buildList size equals: 2.
	self
		assert: ((replayed versionsOf: 'github://acme/Bar' ifFail: [ :text | self fail: text ]) detect: [ :each | each name = 'v1.1.0' ]) date
		equals: (DateAndTime year: 2020 month: 1 day: 1)
]

{ #category : 'tests' }
MetacelloMVSRecordedRepositorySourceTest >> testStoresItsBaselines [

	| recorded copy baseline projectVersion |
	recorded := MetacelloMVSRecordedRepositorySource new
		            repository: 'github://acme/Foo' versions: #( 'v1.0.0' );
		            repository: 'github://acme/Bar' failsWith: 'no network';
		            repository: 'github://acme/Foo'
		            at: 'v1.0.0'
		            class: #( 'BaselineOfFoo' 'BaselineOf' #(  ) #( 'Version' ) #(  ) )
		            methods: { {
			            false.
			            'baselines'.
			            (self baselineRequiring: { ('Bar' -> 'github://acme/Bar:v1.0.0') }) } }
		            readFrom: 'github://acme/Foo:v1.0.0/src'
		            problems: #( #( #writtenPath #warning 'writes the path src' ) );
		            repository: 'github://acme/Baz' at: 'v1.0.0' unreadable: #( #( #missingBaseline #error 'no baseline' ) );
		            yourself.
	copy := self evaluate: recorded storeString.
	baseline := copy baselineOf: 'Foo' in: 'github://acme/Foo' at: (MetacelloSemanticVersionNumber fromVersionString: 'v1.0.0').
	self
		assert: baseline repositoryDescription equals: 'github://acme/Foo:v1.0.0/src';
		assert: (baseline definitions detect: [ :each | each isClassDefinition ]) classVarNames asArray equals: #( #Version );
		assert: baseline problems first kind equals: #writtenPath;
		assert: baseline problems first severity equals: #warning;
		assert: baseline problems first text equals: 'writes the path src';
		assert: (copy versionsOf: 'github://acme/Bar' ifFail: [ :text | text ]) equals: 'no network';
		deny:
			(copy baselineOf: 'Baz' in: 'github://acme/Baz' at: (MetacelloSemanticVersionNumber fromVersionString: 'v1.0.0')) hasBaseline.
	projectVersion := (MetacelloMVSResolver source: copy) projectVersionOf:
		                  (self selectionOf: 'github://acme/Foo:v1.0.0' project: 'Foo').
	self
		assert: (projectVersion references collect: [ :each | self descriptionOf: each ]) asArray
		equals: #( 'github://acme/Bar:v1.0.0' )
]

{ #category : 'tests' }
MetacelloMVSRecordedRepositorySourceTest >> testStoresOnlyTheMethodsOfTheBaselineClass [
	"Like PCRE2: its baseline package also holds a formatter, which the reading of the baseline never compiles"

	| recorded definitions copy baseline |
	definitions := (MetacelloBaselineDefinitions
		                baselineClassNamed: 'BaselineOfFoo'
		                method: (self baselineRequiring: {  })
		                repository: 'github://acme/Foo:v1.0.0') definitions asOrderedCollection.
	definitions
		add: ((MCClassDefinition named: 'FooFormatter')
				 superclassName: #Object;
				 category: 'BaselineOfFoo';
				 yourself);
		add: (MCMethodDefinition className: 'FooFormatter' selector: #format category: 'formatting' timeStamp: '' source: 'format
	^ codeStream').
	recorded := MetacelloMVSRecordedRepositorySource new
		            repository: 'github://acme/Foo'
		            at: 'v1.0.0'
		            baseline: (MetacelloBaselineDefinitions definitions: definitions repository: 'github://acme/Foo:v1.0.0');
		            yourself.
	copy := self evaluate: recorded storeString.
	baseline := copy baselineOf: 'Foo' in: 'github://acme/Foo' at: (MetacelloSemanticVersionNumber fromVersionString: 'v1.0.0').
	self
		assert: ((baseline definitions select: [ :each | each isMethodDefinition ]) collect: [ :each | each className ]) asArray
		equals: #( 'BaselineOfFoo' )
]
