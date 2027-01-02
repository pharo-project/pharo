"
I test that `MetacelloInteractiveResolver` takes the latest version that matches the pattern a repository names (v1.*), and that the repositories themselves know nothing about patterns. The repositories are given to a `MetacelloTestPlatform`, so nothing is fetched.
"
Class {
	#name : 'MetacelloVersionPatternTest',
	#superclass : 'MetacelloTestCase',
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'helpers' }
MetacelloVersionPatternTest >> descriptionIn: aResolution [

	^ aResolution roots first projectSpec repositoryDescriptions first
]

{ #category : 'helpers' }
MetacelloVersionPatternTest >> resolve: aDescription [

	^ Metacello new
		  baseline: 'TestToLock2';
		  repository: aDescription;
		  resolve
]

{ #category : 'running' }
MetacelloVersionPatternTest >> setUp [
	"github://owner/project publishes some versions, and has the baseline of TestToLock2 at two of them"

	super setUp.
	MetacelloPlatform current repository: 'github://owner/project/src' is: (MetacelloVersionsTestRepository names: #( 'v0.9.0' 'v1.2.0' 'v1.10.0' 'v1.2.5' 'v1.11.0-rc1' 'v2.0.0' 'v1' 'latest' )).
	#( 'v1.10.0' 'v1.2.5' ) do: [ :each |
		MetacelloPlatform current repository: 'github://owner/project:' , each , '/src' is: (self tonelRepositoryHolding: #( 'TestToLock2' )) ]
]

{ #category : 'tests' }
MetacelloVersionPatternTest >> testAPatternNoVersionMatchesIsAnError [

	| resolution |
	resolution := self resolve: 'github://owner/project:v3.*/src'.

	self
		assert: (resolution errors collect: [ :each | each text ]) asArray
		equals: #( 'github://owner/project/src has no version that matches v3.*' )
]

{ #category : 'tests' }
MetacelloVersionPatternTest >> testAPatternTakesTheLatestVersionThatMatches [

	self assert: (self descriptionIn: (self resolve: 'github://owner/project:v1.*/src')) equals: 'github://owner/project:v1.10.0/src'.
	self assert: (self descriptionIn: (self resolve: 'github://owner/project:v1.?/src')) equals: 'github://owner/project:v1.10.0/src'.
	self assert: (self descriptionIn: (self resolve: 'github://owner/project:v1.2.*/src')) equals: 'github://owner/project:v1.2.5/src'
]

{ #category : 'tests' }
MetacelloVersionPatternTest >> testAReferenceTakesTheLatestVersionThatMatches [
	"TestPattern requires TestToLock2 at v1.*"

	| resolution lock2 |
	resolution := Metacello new
		              baseline: 'TestPattern';
		              repository: 'http://repo.com';
		              resolve.

	self deny: resolution hasErrors.
	lock2 := resolution projects detect: [ :each | each name = 'TestToLock2' ].
	self assert: lock2 projectSpec repositoryDescriptions asArray equals: #( 'github://owner/project:v1.10.0/src' )
]

{ #category : 'tests' }
MetacelloVersionPatternTest >> testARepositoryKeepsItsVersionAsWritten [
	"Before, it asked GitHub for the tags as soon as it was created"

	self assert: (MCGitHubRepository location: 'github://owner/project:v1.*/src') projectVersion equals: 'v1.*'
]
