"
Removes this variable from the given class, then adds this variable in all the subclasses of this class.

Usage:
```
| transformation |
transformation := (RBPushDownVariableTransformation 
		instanceVariable: 'foo1'
		class: #RBLintRuleTestData)
		generateChanges.
(StRefactoringPreviewPresenter for: transformation) open
```

Preconditions:
overriden from RBAddVariableTransformation and RBRemoveVariableAccessorTransformation
"
Class {
	#name : 'RBPushDownVariableTransformation',
	#superclass : 'RBCompositeVariableTransformation',
	#category : 'Refactoring-Transformations-Model',
	#package : 'Refactoring-Transformations',
	#tag : 'Model'
}

{ #category : 'preconditions' }
RBPushDownVariableTransformation >> applicabilityPreconditions [

	^ isClassVariable
		  ifTrue: [ self applicabilityPreconditionsForClassVariable ]
		  ifFalse: [ self applicabilityPreconditionsForInstanceVariable ]
]

{ #category : 'preconditions' }
RBPushDownVariableTransformation >> applicabilityPreconditionsForClassVariable [

	^ {
		  (ReDirectlyDefinesSharedVariableCondition
			   class: self definingClass
			   sharedVariables: { variableName }).
		  (ReClassesHaveNoSubclassesCondition new
			   classes: { self definingClass }) not }
]

{ #category : 'preconditions' }
RBPushDownVariableTransformation >> applicabilityPreconditionsForInstanceVariable [

	^ { RBCondition
		  definesInstanceVariable: variableName
		  in: self definingClass }
]

{ #category : 'executing' }
RBPushDownVariableTransformation >> buildTransformations [

	| slot |
	slot := self slotIn: self definingClass.
	^ OrderedCollection new
		add: (RBRemoveVariableTransformation
				model: self model
				variable: variableName
				class: className
				classVariable: isClassVariable);
		addAll: (self variableDefinitionsInHierarchy
			collect: [ :each |
				(RBAddVariableTransformation
				model: self model
				variable: variableName
				class: each
				classVariable: isClassVariable)
					slot: slot;
					yourself ]);
		yourself
]

{ #category : 'preconditions' }
RBPushDownVariableTransformation >> preconditions [

	^ self applicabilityPreconditions
]

{ #category : 'api' }
RBPushDownVariableTransformation >> variable: aVariableName class: aClassName classVariable: aBoolean [

	variableName := aVariableName.
	isClassVariable := aBoolean.
	className := aClassName
]

{ #category : 'private' }
RBPushDownVariableTransformation >> variableDefinitionsInHierarchy [
	"For class variable return only classes that reference the class variable 
	both from instance and class side.
	For instance variable return all subclasses."

	self flag: #pharoTodo. "why the behavior is different for class and instance variable?"
	^ isClassVariable
		ifTrue: [ self definingClass allSubclasses reject: [ :each |
			(each whichSelectorsReferToClassVariable: variableName) isEmpty
			and: [ (each classSide whichSelectorsReferToClassVariable: variableName) isEmpty ] ] ]
		ifFalse: [ self definingClass subclasses ]
]
