"
I test where `EFFormatter` writes the comments of a method: none is lost, merged with another one, glued to the code or moved away from the code it is next to.
I use the default settings. The tests of each kind of expression cover the comment settings.
"
Class {
	#name : 'EFCommentTest',
	#superclass : 'EFTest',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'helpers' }
EFCommentTest >> assertBody: aString isFormattedAs: expectedString [
	"The expected layout is stable: formatting it again does not change it."

	self assert: (self formatBody: aString) equals: expectedString.
	self assert: (self formatBody: expectedString) equals: expectedString
]

{ #category : 'configurations' }
EFCommentTest >> defaultConfiguration [

	^ self contextClass new
]

{ #category : 'helpers' }
EFCommentTest >> formatBody: aString [
	"Answer the body of a method once formatted, without its selector."

	| header |
	header := 'foo' , String cr , String cr , String tab.
	^ (self newFormatter format: (self parserClass parseMethod: header , aString)) allButFirst: header size
]

{ #category : 'running' }
EFCommentTest >> setUp [

	super setUp.
	configurationSelector := #defaultConfiguration
]

{ #category : 'tests' }
EFCommentTest >> testBlankLineBetweenCommentsIsKept [

	self assertBody: '| a |
	"one"

	"two"
	a foo' isFormattedAs: '| a |
	"one"

	"two"
	a foo'
]

{ #category : 'tests' }
EFCommentTest >> testCommentAloneBeforeACascadedMessageStaysAlone [

	self assertBody: 'a
		foo;
		"why"
		bar' isFormattedAs: 'a
		foo;
		"why"
		bar'
]

{ #category : 'tests' }
EFCommentTest >> testCommentBeforeACascadedMessageStaysOnItsLine [

	self assertBody: 'a
		foo;
		"why" bar' isFormattedAs: 'a
		foo;
		"why" bar'
]

{ #category : 'tests' }
EFCommentTest >> testConsecutiveCommentsAreNotMerged [

	self assertBody: '| a |
	"one"
	"two"
	a foo' isFormattedAs: '| a |
	"one"
	"two"
	a foo'
]

{ #category : 'tests' }
EFCommentTest >> testConsecutiveCommentsOnTheSameLineAreNotMerged [

	self assertBody: '| a |
	"one" "two"
	a foo' isFormattedAs: '| a |
	"one" "two"
	a foo'
]
