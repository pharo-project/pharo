"
Checks for unconditional recursion that might cause the image to hang when executed.
"
Class {
	#name : 'ReUnconditionalRecursionRule',
	#superclass : 'ReNodeMatchRule',
	#category : 'General-Rules-Potential Bugs',
	#package : 'General-Rules',
	#tag : 'Potential Bugs'
}

{ #category : 'testing - interest' }
ReUnconditionalRecursionRule class >> checksMethod [

	^ true
]

{ #category : 'accessing' }
ReUnconditionalRecursionRule class >> groupSelector [

	^ #potentialBugsGroup
]

{ #category : 'accessing' }
ReUnconditionalRecursionRule class >> ruleName [
	^ 'Unconditional recursion'
]

{ #category : 'accessing' }
ReUnconditionalRecursionRule class >> severity [
	^ 'error'
]

{ #category : 'manifest' }
ReUnconditionalRecursionRule class >> uniqueIdentifierName [
	"This number should be unique and should change only when the rule completely change semantics"

	^'UnconditionalRecursionRule'
]

{ #category : 'hooks' }
ReUnconditionalRecursionRule >> afterCheck: aNode mappings: mappingDict [
	^ (mappingDict at: '`@.before') noneSatisfy: #containsReturn
]

{ #category : 'initialization' }
ReUnconditionalRecursionRule >> initialize [
	super initialize.
	self addMatchingMethod:
		'`@message: `@args
			| `@temps |
			`@.before.
			self `@message: `@args.
			`@.after'
]
