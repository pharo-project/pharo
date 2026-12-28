"
There is a big warning about the design of these tests. 
The context is not initialized so that we are sure about the configuration we are building. 

"
Class {
	#name : 'EFTest',
	#superclass : 'ParametrizedTestCase',
	#instVars : [
		'configurationSelector',
		'formatterClass',
		'contextClass'
	],
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'building suites' }
EFTest class >> testParameters [

	^ ParametrizedTestMatrix new
			addCase: { #formatterClass -> EFFormatter. #contextClass -> EFContext };
		yourself.
]

{ #category : 'helpers' }
EFTest >> assertBody: aString isFormattedAs: expectedString [
	"The expected layout is stable: formatting it again does not change it."

	self assert: (self formatBody: aString) equals: expectedString.
	self assert: (self formatBody: expectedString) equals: expectedString
]

{ #category : 'accessing' }
EFTest >> contextClass [
	^ contextClass
]

{ #category : 'accessing' }
EFTest >> contextClass: anObject [
	contextClass := anObject
]

{ #category : 'helpers' }
EFTest >> formatBody: aString [
	"Answer the body of a method once formatted, without its selector."

	| header |
	header := String streamContents: [ :stream |
		          stream
			          nextPutAll: 'foo';
			          cr;
			          cr;
			          tab ].
	^ (self newFormatter format: (self parserClass parseMethod: header , aString)) allButFirst: header size
]

{ #category : 'hooks' }
EFTest >> formatExpression: anExpression [

	| expr |
	expr := self parseExpression: anExpression.
	^ self newFormatter format: expr.
]

{ #category : 'hooks' }
EFTest >> formatterClass [

	^ formatterClass
]

{ #category : 'hooks' }
EFTest >> formatterClass: aFormatterClass [
	formatterClass := aFormatterClass
]

{ #category : 'hooks' }
EFTest >> newFormatter [
	^ self formatterClass new
		installNewContext: (self perform: configurationSelector)
		yourself
]

{ #category : 'hooks' }
EFTest >> parseExpression: anExpression [

	^ self parserClass parseExpression: anExpression
]

{ #category : 'hooks' }
EFTest >> parserClass [
	^ OCParser
]
