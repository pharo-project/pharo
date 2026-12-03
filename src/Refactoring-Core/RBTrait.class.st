"
I am the model of the instance side of a trait in a refactoring model: an `RBClass` without superclass (`superclass` answers nil) that also knows the classes using it (`users`, as models of the same namespace).

## Examples

```
RBTrait instanceTComparable
```

## Usage

`RBNamespace` creates me instead of an `RBClass` when the modeled behavior is a trait (`createNewClassFor:`, or `defineClass:` for a new trait), together with my `RBTraitedMetaclass` (see `RBEntity`).
"
Class {
	#name : 'RBTrait',
	#superclass : 'RBClass',
	#instVars : [
		'users'
	],
	#category : 'Refactoring-Core-Model',
	#package : 'Refactoring-Core',
	#tag : 'Model'
}

{ #category : 'instances' }
RBTrait class >> instanceTComparable [
	"The model of the instance side of the existing trait TComparable."

	<sampleInstance>
	^ self existingNamed: #TComparable model: self modelOnWholeSystem
]

{ #category : 'accessing' }
RBTrait >> definesInstanceVariable: aString [
	^ self directlyDefinesInstanceVariable: aString
]

{ #category : 'testing' }
RBTrait >> isTrait [
	^ true
]

{ #category : 'accessing' }
RBTrait >> superclass [
	^ nil
]

{ #category : 'accessing' }
RBTrait >> users [
	^ users ifNil: [ users := realClass users collect: [ :e | model classNamed: e name ] ]
]
