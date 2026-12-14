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
MetacelloMVSRepositorySourceTest >> fooAt: aVersionString [
	"The baseline of Foo the source reads in github://acme/Foo at aVersionString, its problems findings of report"

	report := MetacelloMVSProjectVersion new
		          request: MetacelloUserRequest new;
		          yourself.
	^ source baselineOf: 'Foo' in: 'github://acme/Foo' at: (MetacelloSemanticVersionNumber fromVersionString: aVersionString) into: report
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
	self fooAt: 'v1.0.0'.
	self assert: (report findings anySatisfy: [ :each |
			 each isWarning and: [ each kind = #fileTreeFormat ] ])
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> testAVersionInTonelFormatHasNoWarning [

	repository version: 'v1.0.0' baseline: self fooBaseline.
	self fooAt: 'v1.0.0'.
	self assert: report findings isEmpty
]

{ #category : 'tests' }
MetacelloMVSRepositorySourceTest >> testAVersionWithoutBaselineIsAnError [

	repository version: 'v1.0.0' baseline: nil.
	self deny: (self fooAt: 'v1.0.0') hasBaseline.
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

	| baseline |
	repository version: 'v1.0.0' baseline: self fooBaseline.
	baseline := self fooAt: 'v1.0.0'.
	self
		assert: baseline hasBaseline;
		assert: baseline repositoryDescription equals: 'github://acme/Foo:v1.0.0';
		assert: report findings isEmpty
]
