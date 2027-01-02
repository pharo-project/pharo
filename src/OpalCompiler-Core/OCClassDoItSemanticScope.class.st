"
I am a scope for DoIt expressions that will be executed on an instance of a given class.

The expression sees the variables of the class: instance variables, class variables, etc. I do not know the receiver, only its class. The one who executes the code knows the receiver, see `OpalEvaluator`.

```
OCClassDoItSemanticScope targetingClass: Point
```
"
Class {
	#name : 'OCClassDoItSemanticScope',
	#superclass : 'OCDoItSemanticScope',
	#instVars : [
		'targetClass'
	],
	#category : 'OpalCompiler-Core-Semantics',
	#package : 'OpalCompiler-Core',
	#tag : 'Semantics'
}

{ #category : 'instance creation' }
OCClassDoItSemanticScope class >> targetingClass: aClass [

	^ self new targetClass: aClass
]

{ #category : 'accessing' }
OCClassDoItSemanticScope >> targetClass [

	^ targetClass
]

{ #category : 'accessing' }
OCClassDoItSemanticScope >> targetClass: aClass [

	targetClass := aClass
]
