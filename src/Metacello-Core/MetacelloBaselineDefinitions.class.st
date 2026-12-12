"
I am what a repository source answers for one version: the Monticello definitions of its BaselineOf class, as read from wherever the source keeps it, with the problems the source found while reading it. MetacelloMVSGraph runs them in the sandbox.

definitions: the class and method definitions of the BaselineOf, or nil when there is no baseline to read (then problems say why).
repositoryDescription: where the baseline was read from, as repository:version/path, what the baseline sees as its own repository.
problems: { kind. severity. text } for each problem found while reading (no baseline, an obsolete file format, a written path), severity #error or #warning. The graph makes them findings, about the request that first reads this version (see addProblemsTo:). MetacelloMVSRecordedRepositorySource records them in this same form.
"
Class {
	#name : 'MetacelloBaselineDefinitions',
	#superclass : 'Object',
	#instVars : [
		'definitions',
		'repositoryDescription',
		'problems'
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

{ #category : 'instance creation' }
MetacelloBaselineDefinitions class >> error: aKind text: aString [
	"No baseline, because of an error"

	^ self none
		  error: aKind text: aString;
		  yourself
]

{ #category : 'instance creation' }
MetacelloBaselineDefinitions class >> none [
	"No baseline was found: the problems added say why"

	^ self new
]

{ #category : 'accessing' }
MetacelloBaselineDefinitions >> addProblemsTo: aReport [
	"Give my problems to aReport, anything that answers error:text: and warning:text:. I keep them until then: who asked is known only when the graph reads me"

	problems do: [ :each |
		each second = #error
			ifTrue: [ aReport error: each first text: each third ]
			ifFalse: [ aReport warning: each first text: each third ] ]
]

{ #category : 'accessing' }
MetacelloBaselineDefinitions >> definitions [

	^ definitions
]

{ #category : 'accessing' }
MetacelloBaselineDefinitions >> error: aKind text: aString [
	"Keep the problem as { kind. severity. text }: who asked is known only when the graph reads me"

	^ problems add: {
			  aKind.
			  #error.
			  aString }
]

{ #category : 'testing' }
MetacelloBaselineDefinitions >> hasBaseline [

	^ definitions isNotNil
]

{ #category : 'initialization' }
MetacelloBaselineDefinitions >> initialize [

	super initialize.
	problems := OrderedCollection new
]

{ #category : 'accessing' }
MetacelloBaselineDefinitions >> problems [

	^ problems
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

{ #category : 'accessing' }
MetacelloBaselineDefinitions >> warning: aKind text: aString [
	"Keep the problem as { kind. severity. text }: who asked is known only when the graph reads me"

	^ problems add: {
			  aKind.
			  #warning.
			  aString }
]
