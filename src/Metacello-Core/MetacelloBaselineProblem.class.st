"
I am a problem a repository source found while reading a baseline: no baseline, an obsolete file format, a written path.

- kind: a symbol naming the problem (#missingBaseline, #fileTreeFormat...);
- severity: #error or #warning;
- text: the problem, for people.

Who asked for the baseline is known only when a resolver reads it: then I become a MetacelloResolutionFinding about that request (see #findingAbout:).
"
Class {
	#name : 'MetacelloBaselineProblem',
	#superclass : 'Object',
	#instVars : [
		'kind',
		'severity',
		'text'
	],
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'instance creation' }
MetacelloBaselineProblem class >> severity: aSeverity kind: aKind text: aString [

	^ self new setSeverity: aSeverity kind: aKind text: aString
]

{ #category : 'converting' }
MetacelloBaselineProblem >> findingAbout: aRequest [
	"Me as a finding about aRequest, added to its findings"

	^ MetacelloResolutionFinding
		  severity: severity
		  kind: kind
		  text: text
		  request: aRequest
]

{ #category : 'accessing' }
MetacelloBaselineProblem >> kind [

	^ kind
]

{ #category : 'printing' }
MetacelloBaselineProblem >> printOn: aStream [

	aStream
		nextPutAll: severity;
		nextPutAll: ': ';
		nextPutAll: text
]

{ #category : 'initialization' }
MetacelloBaselineProblem >> setSeverity: aSeverity kind: aKind text: aString [

	severity := aSeverity.
	kind := aKind.
	text := aString
]

{ #category : 'accessing' }
MetacelloBaselineProblem >> severity [

	^ severity
]

{ #category : 'accessing' }
MetacelloBaselineProblem >> text [

	^ text
]
