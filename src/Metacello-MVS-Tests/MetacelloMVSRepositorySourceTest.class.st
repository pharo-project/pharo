"
I test how MetacelloRepositorySource asks the repositories Metacello's platform creates for their versions and baselines, on a test platform and repository.
"
Class {
	#name : 'MetacelloMVSRepositorySourceTest',
	#superclass : 'MetacelloTestCase',
	#instVars : [
		'platform',
		'repository',
		'source',
		'report'
	],
	#category : 'Metacello-MVS-Tests',
	#package : 'Metacello-MVS-Tests'
}

{ #category : 'helpers' }
MetacelloMVSRepositorySourceTest >> fooAt: aVersionString ifFound: aBlock [
	"Read the baseline of Foo in github://acme/Foo at aVersionString, given to aBlock when there is one; its problems are findings of report"

	report := MetacelloMVSProjectVersion new
		          request: MetacelloUserRequest new;
		          yourself.
	source
		baselineOf: 'Foo'
		in: 'github://acme/Foo'
		at: (MetacelloSemanticVersionNumber fromVersionString: aVersionString)
		into: report
		ifFound: aBlock
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> fooBaseline [

	^ (MetacelloBaselineDefinitions
		   baselineClassNamed: 'BaselineOfFoo'
		   method: 'baseline: spec
	<baseline>
	spec for: #common do: [ spec package: ''Core'' ]'
		   repository: 'github://acme/Foo:v1.0.0') definitions
]

{ #category : 'running' }
MetacelloMVSRepositorySourceTest >> setUp [

	super setUp.
	platform := MetacelloTestPlatform new.
	MetacelloPlatform current: platform.
	repository := MetacelloMVSTestRepository new.
	platform repository: 'github://acme/Foo' is: repository.
	source := MetacelloRepositorySource new
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> testARepositoryWithoutVersionsAnswersNone [

	self assert: (source versionsOf: 'github://acme/Bar' ifFail: [ :text | text ]) isEmpty
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> testAVersionInFileTreeFormatIsAWarning [

	repository
		version: 'v1.0.0' baseline: self fooBaseline;
		fileFormat: #filetree.
	self fooAt: 'v1.0.0' ifFound: [ :baseline | ].
	self assert: (report findings anySatisfy: [ :each |
			 each isWarning and: [ each kind = #fileTreeFormat ] ])
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> testAVersionInTonelFormatHasNoWarning [

	repository version: 'v1.0.0' baseline: self fooBaseline.
	self fooAt: 'v1.0.0' ifFound: [ :baseline | ].
	self assert: report findings isEmpty
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> testAVersionWithoutBaselineIsAnError [

	repository version: 'v1.0.0' baseline: nil.
	self fooAt: 'v1.0.0' ifFound: [ :baseline | self fail: 'no baseline to read' ].
	self assert: (report findings anySatisfy: [ :each |
			 each isError and: [ each kind = #missingBaseline ] ])
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> testAnswersTheVersionsOfTheRepository [

	repository version: 'v1.0.0' baseline: self fooBaseline.
	self
		assert: ((source versionsOf: 'github://acme/Foo' ifFail: [ :text | self fail: text ]) collect: [ :each | each name ]) asArray
		equals: #( 'v1.0.0' )
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> testReadsTheBaselineFromTheRepository [

	| read |
	repository version: 'v1.0.0' baseline: self fooBaseline.
	read := false.
	self fooAt: 'v1.0.0' ifFound: [ :baseline |
		read := true.
		self assert: baseline repositoryDescription equals: 'github://acme/Foo:v1.0.0' ].
	self
		assert: read;
		assert: report findings isEmpty
]
