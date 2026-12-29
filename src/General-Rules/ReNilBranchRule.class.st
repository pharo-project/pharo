"
this smell arise when a branch nil useless is detected.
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
