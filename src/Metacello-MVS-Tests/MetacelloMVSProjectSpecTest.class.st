"
I test what MVS reads from a project spec: its repository, version and path, through Metacello's repository objects (the graph), and what its version means (the resolver): a minimum, a floating tag, or no version.
"
Class {
	#name : 'MetacelloMVSProjectSpecTest',
	#superclass : 'MetacelloTestCase',
	#instVars : [
		'graph',
		'resolver',
		'source'
	],
	#category : 'Metacello-MVS-Tests',
	#package : 'Metacello-MVS-Tests'
}

{ #category : 'helpers' }
MetacelloMVSProjectSpecTest >> directory: aPathString [
	"A directory repository's description as this platform writes it: on Windows /work/a is written tonel://\work\a"

	^ 'tonel://' , aPathString asFileReference fullName
]

{ #category : 'running' }
MetacelloMVSProjectSpecTest >> setUp [

	super setUp.
	source := MetacelloMVSRecordedRepositorySource new.
	graph := MetacelloMVSGraph new.
	resolver := MetacelloMVSResolver on: graph source: source
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> spec: aRepositoryString [

	^ MetacelloMVSResolverTest specAt: aRepositoryString
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testABranchOrNoVersionIsNotAMinimum [

	self
		deny: (resolver isVersioned: (self spec: 'github://o/n:master/src'));
		deny: (resolver isVersioned: (self spec: 'github://o/n'));
		assert: (resolver isVersioned: (self spec: 'github://o/n:v1.6.0/src'))
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testADirectoryIsNamedByItsWholeDescription [

	self assert: (resolver repositoryUrlOf: (self spec: (self directory: '/tmp/n/src'))) equals: (self directory: '/tmp/n/src')
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testAFloatingVersionIsTheFirstOfItsSeries [

	self
		assert: (resolver isFloating: (self spec: 'github://o/n:v1.6.x/src'));
		assert: (resolver minimumOf: (self spec: 'github://o/n:v1.6.x/src'))
		equals: (MetacelloSemanticVersionNumber fromVersionString: 'v1.6.0');
		assert: (resolver minimumOf: (self spec: 'github://o/n:v1.x.x/src'))
		equals: (MetacelloSemanticVersionNumber fromVersionString: 'v1.0.0');
		deny: (resolver isFloating: (self spec: 'github://o/n:v1.6.0/src'))
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testAPatternIsTheFirstVersionOfItsSeries [
	"The tags of the repository are not asked: o/n does not exist"

	#( 'github://o/n:v1.*/src' 'github://o/n:v1.?/src' ) do: [ :each |
			self
				assert: (resolver isFloating: (self spec: each));
				assert: (resolver minimumOf: (self spec: each)) equals: (MetacelloSemanticVersionNumber fromVersionString: 'v1.0.0') ]
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testAVersionIsItsMinimum [

	self
		assert: (resolver minimumOf: (self spec: 'github://o/n:v1.2.3/src'))
		equals: (MetacelloSemanticVersionNumber fromVersionString: 'v1.2.3')
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testOnlyASpecNotInDevModeNorFromThePharoVersionSelectsAVersion [

	self
		assert: (self spec: 'github://o/n:v1.0.0/src') shouldSelectVersion;
		deny: ((self spec: 'github://o/n:master/src')
			 beDev;
			 yourself) shouldSelectVersion;
		deny:
		(MetacelloMVSGraph new specFor: MetacelloPharoVersion repositoryDescription project: 'Bar' loads: #(  )) shouldSelectVersion
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testOnlyRepositoriesThatPublishVersionsHaveVersions [

	source
		repository: 'github://o/n' versions: #( 'v1.6.0' );
		repository: 'github://o/m' versions: #(  );
		repository: (self directory: '/tmp/n') versions: #(  ).
	self
		assert: (resolver hasVersions: (self spec: 'github://o/n:v1.6.0/src') ifFail: [ :why | self fail: why ]);
		deny: (resolver hasVersions: (self spec: 'github://o/m:v1.6.0/src') ifFail: [ :why | self fail: why ]);
		deny: (resolver hasVersions: (self spec: (self directory: '/tmp/n')) ifFail: [ :why | self fail: why ])
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testSplitsARepositoryString [

	| spec |
	spec := self spec: 'github://pharo-graphics/Alexandrie:master/src'.
	self
		assert: (resolver repositoryUrlOf: spec) equals: 'github://pharo-graphics/Alexandrie';
		assert: (resolver versionStringOf: spec) equals: 'master'
]

{ #category : 'tests' }
MetacelloMVSProjectSpecTest >> testWithRefWithoutPath [

	self assert: (resolver versionStringOf: (self spec: 'github://owner/name:v1.2.0')) equals: 'v1.2.0'
]
