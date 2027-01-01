"
I am a builder enhancer that applies only to the class named `ShClassWithHooks`. Each time the class installer calls one of my hooks, I evaluate a block with the selector of the hook and the class to replace, which is the new class once it is replaced, and nil when the class is new.

## Variables

### Class instance variables

- **action** (`BlockClosure`): evaluated at each hook. nil when no test gave it.
"
Class {
	#name : 'ShHooksEnhancerMock',
	#superclass : 'ShDefaultBuilderEnhancer',
	#classInstVars : [
		'action'
	],
	#category : 'Shift-ClassBuilder-Tests-Mock',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Mock'
}

{ #category : 'testing' }
ShHooksEnhancerMock class >> isApplicableFor: aBuilder [

	^ aBuilder name = #ShClassWithHooks
]

{ #category : 'private' }
ShHooksEnhancerMock class >> runHook: aSelector for: aClass [

	action ifNotNil: [ action value: aSelector value: aClass ]
]

{ #category : 'accessing' }
ShHooksEnhancerMock class >> whenHookCalledDo: aBlock [
	"aBlock gets the selector of the hook and the class to replace. nil removes it"

	action := aBlock
]

{ #category : 'class modifications' }
ShHooksEnhancerMock >> afterInstallingClass: aClassChange [

	self class runHook: #afterInstallingClass: for: aClassChange oldClass
]

{ #category : 'migrating' }
ShHooksEnhancerMock >> afterMigratingClass: aBuilder installer: anInstaller [

	self class runHook: #afterMigratingClass:installer: for: aBuilder oldClass
]

{ #category : 'migrating' }
ShHooksEnhancerMock >> beforeMigratingClass: aBuilder installer: anInstaller [

	self class runHook: #beforeMigratingClass:installer: for: aBuilder oldClass
]

{ #category : 'class modifications' }
ShHooksEnhancerMock >> beforeReplacingClass: aClassChange [

	self class runHook: #beforeReplacingClass: for: aClassChange oldClass
]
