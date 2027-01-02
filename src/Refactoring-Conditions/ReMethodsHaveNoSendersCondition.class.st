Class {
	#name : 'ReMethodsHaveNoSendersCondition',
	#superclass : 'ReMethodsCondition',
	#instVars : [
		'classSelectorsMapping',
		'model',
		'allSelectors'
	],
	#category : 'Refactoring-Conditions',
	#package : 'Refactoring-Conditions'
}

{ #category : 'accessing' }
ReMethodsHaveNoSendersCondition >> allSelectors [
	"A selector can be defined by several of the classes, I only want to look for its senders once."

	^ allSelectors ifNil: [ allSelectors := (classSelectorsMapping flatCollect: #value) asSet ]
]

{ #category : 'initialization' }
ReMethodsHaveNoSendersCondition >> classSelectorsMapping: aDictionary [

	classSelectorsMapping := aDictionary 
]

{ #category : 'testing' }
ReMethodsHaveNoSendersCondition >> isRemoved: aRBMethod [
	"A method with the same selector in another class is not removed, so it can be a sender."

	^ (classSelectorsMapping at: aRBMethod modelClass ifAbsent: [ #(  ) ]) includes: aRBMethod selector
]

{ #category : 'initialization' }
ReMethodsHaveNoSendersCondition >> model: aRBNamespace [

	model := aRBNamespace 
]

{ #category : 'displaying' }
ReMethodsHaveNoSendersCondition >> violationMessageOn: aStream [

	aStream nextPutAll: 'Method(s) have senders:'.
	self violators do: [ :violator |
		aStream
			nextPutAll: violator asString;
			nextPutAll: ';';
			space ]
]

{ #category : 'accessing' }
ReMethodsHaveNoSendersCondition >> violators [

	violators ifNotNil: [ ^ violators ].

	violators := OrderedCollection new.
	self allSelectors do: [ :aSelector |
		model allReferencesTo: aSelector do: [ :aRBMethod |
			(self isRemoved: aRBMethod) ifFalse: [
				violators add: aSelector -> aRBMethod ] ] ].

	^ violators
]
