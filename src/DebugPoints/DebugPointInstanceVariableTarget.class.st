"
I am a debug point target that installs a metalink on an instance variable slot of a class.


"
Class {
	#name : 'DebugPointInstanceVariableTarget',
	#superclass : 'DebugPointClassTarget',
	#instVars : [
		'accessStrategy'
	],
	#category : 'DebugPoints-Implementations',
	#package : 'DebugPoints',
	#tag : 'Implementations'
}

{ #category : 'accessing - classes' }
DebugPointInstanceVariableTarget class >> hitAnnouncementClass [

	^ VariableDebugPointHit
]

{ #category : 'accessing' }
DebugPointInstanceVariableTarget >> accessStrategy [

	^ accessStrategy
]

{ #category : 'accessing' }
DebugPointInstanceVariableTarget >> accessStrategy: aSymbol [

	accessStrategy := aSymbol
]

{ #category : 'private' }
DebugPointInstanceVariableTarget >> addUsersOf: aClass to: users [
	"On the class side, a trait that uses another one does not list its variables, but its own users have them."

	aClass isTrait ifFalse: [ ^ self ].
	aClass traitUsers do: [ :user |
		(user slots anySatisfy: [ :slot | slot name = self instanceVariable name ]) ifTrue: [ users add: user ].
		self addUsersOf: user to: users ]
]

{ #category : 'announcements' }
DebugPointInstanceVariableTarget >> hitAnnouncementOn: aDebugPoint inContext: aContext [

	| announcement |
	announcement := super
		                hitAnnouncementOn: aDebugPoint
		                inContext: aContext.
	^ announcement
		  variableValue:
			  (aContext readVariableNamed: self instanceVariable name);
		  yourself
]

{ #category : 'accessing' }
DebugPointInstanceVariableTarget >> impactedNodes [

	^ self instanceVariable accessingNodesFor: self accessStrategy
]

{ #category : 'installing' }
DebugPointInstanceVariableTarget >> install: aLink [
	"The methods of a trait do not run: each user runs its own copy of them. So the link of a trait's variable also goes on the variable of each user."

	super install: aLink.
	self traitUsers do: [ :user | self install: aLink on: user ]
]

{ #category : 'private' }
DebugPointInstanceVariableTarget >> install: aLink on: aClassOrObject [

	aClassOrObject
		link: aLink
		toSlotNamed: self instanceVariable name
		option: self accessStrategy
]

{ #category : 'accessing' }
DebugPointInstanceVariableTarget >> instanceVariable [

	^ self target
]

{ #category : 'accessing' }
DebugPointInstanceVariableTarget >> instanceVariable: anInstanceVariable [

	self target: anInstanceVariable
]

{ #category : 'testing' }
DebugPointInstanceVariableTarget >> isReadOnly [

	^ accessStrategy = #read
]

{ #category : 'testing' }
DebugPointInstanceVariableTarget >> isReadWrite [

	^ accessStrategy = #all
]

{ #category : 'testing' }
DebugPointInstanceVariableTarget >> isWriteOnly [

	^ accessStrategy = #write
]

{ #category : 'removing' }
DebugPointInstanceVariableTarget >> removeFromMethod: aMethod for: aDebugPoint [

	(aDebugPoint nodes select: [ :n |
		 n methodNode compiledMethod == aMethod ]) do: [ :n |
		aDebugPoint removeNode: n ]
]

{ #category : 'accessing' }
DebugPointInstanceVariableTarget >> targetClass [

	^ self instanceVariable owningClass
]

{ #category : 'private' }
DebugPointInstanceVariableTarget >> traitUsers [
	"The classes and traits that get my variable from the trait that defines it, directly or through another trait. None when a class defines it."

	| users |
	users := IdentitySet new.
	self addUsersOf: self targetClass to: users.
	^ users
]
