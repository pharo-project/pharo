"
I am a trait with a variable on each side, and methods that read and write it.
The tests install links on these variables.

Example:

	TReflectivityExamples link: MetaLink new toSlotNamed: #instVar option: #read
"
Trait {
	#name : 'TReflectivityExamples',
	#instVars : [
		'instVar'
	],
	#classInstVars : [
		'instVar'
	],
	#category : 'Reflectivity-Tests-Data',
	#package : 'Reflectivity-Tests',
	#tag : 'Data'
}

{ #category : 'accessing' }
TReflectivityExamples classSide >> instVar [

	^ instVar
]

{ #category : 'accessing' }
TReflectivityExamples classSide >> instVar: anObject [

	instVar := anObject
]

{ #category : 'accessing' }
TReflectivityExamples >> instVar [

	^ instVar
]

{ #category : 'accessing' }
TReflectivityExamples >> instVar: anObject [

	instVar := anObject
]
