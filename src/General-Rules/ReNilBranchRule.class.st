"
I report a conditional whose second branch only answers `nil`, because the conditional answers `nil` without that branch too.

For example, I report this method. Nobody uses the value of the conditional, so its `nil` branch is useless:

```
method
	x
		ifTrue: [ self foo ]
		ifFalse: [ nil ].
	^ 33
```

I also report it when the value is assigned, as in `y := x ifTrue: [ self foo ] ifFalse: [ nil ]`.

I do not report this method, because it returns the value of the conditional:

```
method
	^ x
		ifTrue: [ self foo ]
		ifFalse: [ nil ]
```

Here the `nil` branch shows that the method can return `nil`. Without it, `ReReturnsIfTrueRule` reports the method.
"
Class {
	#name : 'ReNilBranchRule',
	#superclass : 'ReNodeRewriteRule',
	#category : 'General-Rules-Design Flaws',
	#package : 'General-Rules',
	#tag : 'Design Flaws'
}

{ #category : 'accessing' }
ReNilBranchRule class >> groupSelector [

	^ #designFlawGroup
]

{ #category : 'accessing' }
ReNilBranchRule class >> ruleName [
	^ 'branch nil is useless'
]

{ #category : 'hooks' }
ReNilBranchRule >> afterCheck: aNode mappings: mappingDict [
	"Accept the nil branch when the value is returned: without it, ReReturnsIfTrueRule reports the method"

	^ aNode parent isReturn not
]

{ #category : 'initialization' }
ReNilBranchRule >> initialize [

	super initialize
		replace: '`@condition ifTrue: [ `@.statements] ifFalse: [ nil ]'
		with: '`@condition ifTrue: [ `@.statements]';
		replace: '`@condition ifFalse: [ `@.statements] ifTrue: [ nil ]'
		with: '`@condition ifFalse: [ `@.statements]'
]
