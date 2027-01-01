Class {
	#name : 'EFContextTest',
	#superclass : 'TestCase',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'tests' }
EFContextTest >> testMultiLineMessagesClassSide [

	| messageList |
	
	messageList := EFFormatter multiLineMessages.
	self assert: (messageList includes: 'ifTrue:').  
	self assert: (messageList includes: 'ifFalse:').
]

{ #category : 'tests' }
EFContextTest >> testMultiLineMessagesSetting [

	| builderClass builder setting original |
	builderClass := self class environment at: #SettingsBuilder ifAbsent: [ ^ self skip ].
	builder := builderClass forPragmaNamed: #systemsettings.
	setting := builder settings detect: [ :each | each name = #multiLineMessages ].

	self assert: setting realValue isString.
	self assert: setting realValue equals: setting defaultValue.

	original := setting realValue.
	[
	setting realValue: 'ifTrue: ifFalse:'.
	self assert: setting realValue equals: 'ifTrue: ifFalse:'.
	self assert: EFFormatter multiLineMessages equals: #( 'ifTrue:' 'ifFalse:' ) ]
		ensure: [ setting realValue: original ]
]

{ #category : 'tests' }
EFContextTest >> testNumberOfSpaces [

	| context |
	context := EFContext new. 
	self assert: context indentExtraSpaces equals: ''
]

{ #category : 'tests' }
EFContextTest >> testOneLineMessage [

	| context |
	context := EFContext new. 
	self assert: (context oneLineMessages includes: 'to:').
	self assert: (context oneLineMessages includes: 'to:do:').
]

{ #category : 'tests' }
EFContextTest >> testOneLineMessageClassSide [

	| messageList |
	messageList := EFFormatter oneLineMessages.
	self assert: (messageList includes: 'to:').  
	self assert: (messageList includes: 'to:do:').

]

{ #category : 'tests' }
EFContextTest >> testOneLineMessagesSetting [

	| builderClass builder setting original |
	builderClass := self class environment at: #SettingsBuilder ifAbsent: [ ^ self skip ].
	builder := builderClass forPragmaNamed: #systemsettings.
	setting := builder settings detect: [ :each | each name = #oneLineMessages ].

	self assert: setting realValue isString.
	self assert: setting realValue equals: setting defaultValue.

	original := setting realValue.
	[
	setting realValue: 'to: to:do:'.
	self assert: setting realValue equals: 'to: to:do:'.
	self assert: EFFormatter oneLineMessages equals: #( 'to:' 'to:do:' ) ]
		ensure: [ setting realValue: original ]
]
