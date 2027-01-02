Class {
	#name : 'MetacelloDirective',
	#superclass : 'Object',
	#instVars : [
		'spec',
		'isInImage'
	],
	#category : 'Metacello-Core-Directives',
	#package : 'Metacello-Core',
	#tag : 'Directives'
}

{ #category : 'accessing' }
MetacelloDirective class >> spec: aSpec [

	^ self new
		  spec: aSpec;
		  yourself
]

{ #category : 'visiting' }
MetacelloDirective >> acceptVisitor: aVisitor [

	self subclassResponsibility
]

{ #category : 'actions' }
MetacelloDirective >> addTo: aLoaderDirective [

	aLoaderDirective add: self
]

{ #category : 'accessing' }
MetacelloDirective >> beInImage [
	"My package is already in the image: I stay in the plan, but I am neither fetched nor loaded (see MetacelloScriptEngine>>isInImage:)"

	isInImage := true
]

{ #category : 'initialization' }
MetacelloDirective >> initialize [

	super initialize.
	isInImage := false
]

{ #category : 'testing' }
MetacelloDirective >> isInImage [

	^ isInImage
]

{ #category : 'printing' }
MetacelloDirective >> label [

	^ self spec label
]

{ #category : 'enumerating' }
MetacelloDirective >> packageDirectivesDo: aBlock [
]

{ #category : 'printing' }
MetacelloDirective >> printOn: aStream [

	self printOn: aStream indent: 0
]

{ #category : 'printing' }
MetacelloDirective >> printOn: aStream indent: indent [

	indent timesRepeat: [ aStream tab ].
	aStream
		nextPutAll: self title;
		nextPutAll: ' : ';
		nextPutAll: self label.
	self isInImage ifTrue: [ aStream nextPutAll: ' (already in the image)' ]
]

{ #category : 'printing' }
MetacelloDirective >> printString [
	"Explicit override of superclass implementation. When you are printing a loadDirective it is annoying to have it truncated."

	^ String streamContents: [ :s | self printOn: s ]
]

{ #category : 'accessing' }
MetacelloDirective >> spec [

	^ spec
]

{ #category : 'initialization' }
MetacelloDirective >> spec: packageOrVersionSpec [

	spec := packageOrVersionSpec
]

{ #category : 'accessing' }
MetacelloDirective >> title [

	self subclassResponsibility
]
