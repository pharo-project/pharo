"
Called in the debugger to generate methods when you click on the create button
"
Class {
	#name : 'DynamicMessageImplementor',
	#superclass : 'Object',
	#instVars : [
		'message',
		'class',
		'argumentNames',
		'stream'
	],
	#category : 'Debugger-Model-Utilities',
	#package : 'Debugger-Model',
	#tag : 'Utilities'
}

{ #category : 'instance creation' }
DynamicMessageImplementor class >> for: aMessage in: aClass [

	^ self new initializeFor: aMessage in: aClass
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> argumentNameAt: anIndex [

	| argumentName argument |

	argument := message arguments at: anIndex.
	argumentName := argument class canonicalArgumentName.

	[ argumentNames includes: argumentName ] whileTrue: [ argumentName := argumentName , anIndex asString ].
	argumentNames add: argumentName.

	^ argumentName
]

{ #category : 'testing' }
DynamicMessageImplementor >> hasParameter: aKeyword [

	^ aKeyword last = $: or: [ message selector isInfix ]
]

{ #category : 'initialization' }
DynamicMessageImplementor >> initializeFor: aMessage in: aClass [

	message := aMessage.
	class := aClass
]

{ #category : 'testing' }
DynamicMessageImplementor >> isMessageAGetter [

	^ message numArgs = 0 and: [ class instVarNames includes: message selector ]
]

{ #category : 'testing' }
DynamicMessageImplementor >> isMessageASetter [

	^ message numArgs = 1 and: [ class instVarNames includes: message selector allButLast ]
]

{ #category : 'testing' }
DynamicMessageImplementor >> messageShouldBeImplemented [

	^ (self isMessageAGetter | self isMessageASetter) not
]

{ #category : 'evaluating' }
DynamicMessageImplementor >> value [

	argumentNames := Set new.
	stream := WriteStream on: String new.
	self writeSourceCode.

	^ stream contents
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> write: aKeyword of: anIndex [

	stream nextPutAll: aKeyword.
	self writeArgumentNameIfNecessaryOf: aKeyword at: anIndex
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeArgumentNameAt: anIndex [

	| argumentName |

	argumentName := self argumentNameAt: anIndex.
	stream
		nextPutAll: ' ';
		nextPutAll: argumentName;
		space
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeArgumentNameIfNecessaryOf: aKeyword at: anIndex [

	(self hasParameter: aKeyword) ifTrue: [ self writeArgumentNameAt: anIndex ]
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeGetterSourceCode [

	stream
		newLine;
		tab;
		nextPutAll: '^ ';
		nextPutAll: message selector
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeGetterSourceCodeIfNecessary [

	self isMessageAGetter ifTrue: [ self writeGetterSourceCode ]
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeMethodName [

	message selector keywords doWithIndex: [ :aKeyword :anIndex | self write: aKeyword of: anIndex ]
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeSetterSourceCode [

	stream
		newLine;
		tab;
		nextPutAll: message selector allButLast;
		nextPutAll: ' := ';
		nextPutAll: argumentNames anyOne
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeSetterSourceCodeIfNecessary [

	self isMessageASetter ifTrue: [ self writeSetterSourceCode ]
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeShouldBeImplemented [

	stream
		newLine;
		tab;
		nextPutAll: 'self ';
		nextPutAll: #shouldBeImplemented;
		nextPut: $.
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeShouldBeImplementedIfNecessary [

	self messageShouldBeImplemented ifTrue: [ self writeShouldBeImplemented ]
]

{ #category : 'private - evaluating' }
DynamicMessageImplementor >> writeSourceCode [

	self writeMethodName.
	self writeShouldBeImplementedIfNecessary.
	self writeGetterSourceCodeIfNecessary.
	self writeSetterSourceCodeIfNecessary
]
