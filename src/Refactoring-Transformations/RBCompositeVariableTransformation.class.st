Class {
	#name : 'RBCompositeVariableTransformation',
	#superclass : 'RBCompositeTransformation',
	#instVars : [
		'variableName',
		'isClassVariable',
		'className'
	],
	#category : 'Refactoring-Transformations-Model-Unused',
	#package : 'Refactoring-Transformations',
	#tag : 'Model-Unused'
}

{ #category : 'api' }
RBCompositeVariableTransformation class >> classVariable: aVariableName class: aClassName [

	^ self new
		variable: aVariableName
		class: aClassName
		classVariable: true;
		yourself
]

{ #category : 'api' }
RBCompositeVariableTransformation class >> instanceVariable: aVariableName class: aClassName [

	^ self new
		variable: aVariableName
		class: aClassName
		classVariable: false;
		yourself
]

{ #category : 'api' }
RBCompositeVariableTransformation class >> model: aRBModel classVariable: aVariableName class: aClassName [

	^ self new
		model: aRBModel;
		variable: aVariableName
		class: aClassName
		classVariable: true;
		yourself
]

{ #category : 'api' }
RBCompositeVariableTransformation class >> model: aRBModel instanceVariable: aVariableName class: aClassName [

	^ self new
		model: aRBModel;
		variable: aVariableName
		class: aClassName
		classVariable: false;
		yourself
]

{ #category : 'api' }
RBCompositeVariableTransformation class >> model: aRBModel variable: aVariableName class: aClassName isClassVariable: aBoolean [

	^ self new
		model: aRBModel;
		variable: aVariableName
		class: aClassName
		classVariable: aBoolean;
		yourself
]

{ #category : 'api' }
RBCompositeVariableTransformation class >> variable: aVariableName class: aClassName isClassVariable: aBoolean [

	^ self new
		variable: aVariableName
		class: aClassName
		classVariable: aBoolean;
		yourself
]

{ #category : 'accessing' }
RBCompositeVariableTransformation >> definingClass [

	^ self model classObjectFor: className
]

{ #category : 'accessing' }
RBCompositeVariableTransformation >> slotIn: aRBClass [
	"The slot that defines my instance variable in the class aRBClass stands for, so that moving it keeps its kind and arguments. Nil for a class variable, for a slot the class inherits, or for a class only the model knows"

	isClassVariable ifTrue: [ ^ nil ].
	^ aRBClass realClass ifNotNil: [ :class | class localSlots detect: [ :each | each name = variableName asSymbol ] ifNone: [ nil ] ]
]
