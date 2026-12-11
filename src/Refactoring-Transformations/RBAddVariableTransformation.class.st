"
Adds a variable in a class. It is necessary to indicate whether the variable is an instance or class variable.

Usage:
```
| transformation |
transformation := (RBAddVariableTransformation 
	variable: 'asdf'
	class: #RBVariableTransformation
	classVariable: false)
	generateChanges. 
(StRefactoringPreviewPresenter for: transformation) open
```

Preconditions:
- the variable name should not be a class name
- the class (and any class in the hierarchy) should not have a variable with the same name
"
Class {
	#name : 'RBAddVariableTransformation',
	#superclass : 'RBVariableTransformation',
	#instVars : [
		'slot'
	],
	#category : 'Refactoring-Transformations-Model-Unused',
	#package : 'Refactoring-Transformations',
	#tag : 'Model-Unused'
}

{ #category : 'preconditions' }
RBAddVariableTransformation >> applicabilityPreconditions [

	| conds |
	class := self definingClass.
	conds := isClassVariable
		         ifTrue: [
			         {
				         (RBCondition isMetaclass: class) not.
				         (RBCondition isValidClassVarName: variableName for: class) } ]
		         ifFalse: [
			         { (RBCondition
				          isValidInstanceVariableName: variableName
				          for: class) } ].

	^ conds , {
		self isNotGlobal.
		(RBCondition
			 hierarchyOf: class
			 definesVariable: variableName asString) not }
]

{ #category : 'preconditions' }
RBAddVariableTransformation >> isNotGlobal [

	^ (RBCondition isGlobal: variableName in: self model) not
]

{ #category : 'transforming' }
RBAddVariableTransformation >> privateTransform [

	isClassVariable
		ifTrue: [ self definingClass instanceSide addClassVariable: variableName ]
		ifFalse: [ slot
			ifNil: [ self definingClass addInstanceVariable: variableName ]
			ifNotNil: [ self definingClass addSlot: slot ] ]
]

{ #category : 'api' }
RBAddVariableTransformation >> slot: aSlot [
	"The slot to add for an instance variable, so the class gets its kind and arguments. Without one, a plain instance variable is added"

	slot := aSlot
]
