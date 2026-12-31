"
I am what a repository source reads for one version: the Monticello definitions of its BaselineOf class, as read from wherever the source keeps it. MetacelloMVSGraph runs them in the sandbox. A source gives me only when there is a baseline to read; the problems found while reading go to the report the reader gives (see MetacelloRepositorySource>>baselineOf:in:at:into:ifFound:).

definitions: the class and method definitions of the BaselineOf.
repositoryDescription: where the baseline was read from, as repository:version/path, what the baseline sees as its own repository.
"
Class {
	#name : 'MetacelloBaselineDefinitions',
	#superclass : 'Object',
	#instVars : [
		'definitions',
		'repositoryDescription'
	],
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'instance creation' }
MetacelloBaselineDefinitions class >> baselineClassNamed: aClassName method: aMethodSource repository: aString [
	"The definitions of a BaselineOf subclass named aClassName with the single method aMethodSource, as baselines written by hand build them"

	^ self
		  definitions: {
				  ((MCClassDefinition named: aClassName)
					   superclassName: #BaselineOf;
					   category: aClassName;
					   yourself).
				  (MCMethodDefinition
					   className: aClassName
					   selector: (OCParser parseMethod: aMethodSource) selector
					   category: #baselines
					   timeStamp: ''
					   source: aMethodSource) }
		  repository: aString
]

{ #category : 'instance creation' }
MetacelloBaselineDefinitions class >> definitions: aCollection repository: aString [

	^ self new setDefinitions: aCollection repository: aString
]

{ #category : 'accessing' }
MetacelloBaselineDefinitions >> definitions [

	^ definitions
]

{ #category : 'accessing' }
MetacelloBaselineDefinitions >> repositoryDescription [

	^ repositoryDescription
]

{ #category : 'running' }
MetacelloBaselineDefinitions >> sandbox [
	"A sandbox to run my baseline in, installed nowhere"

	^ MetacelloBaselineSandbox onDefinitions: self definitions repository: self repositoryDescription
]

{ #category : 'accessing' }
MetacelloBaselineDefinitions >> setDefinitions: aCollection repository: aString [

	definitions := aCollection.
	repositoryDescription := aString
]
