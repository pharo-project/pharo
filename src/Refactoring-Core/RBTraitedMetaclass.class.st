"
I am the model of the class side of a trait in a refactoring model. I behave as an `RBMetaclass`; my class tells the class side of a trait from the one of a class.

## Examples

```
RBTraitedMetaclass instanceTComparableClass
```

## Usage

`RBNamespace` creates me together with my `RBTrait` (see `RBEntity`).
"
Class {
	#name : 'RBTraitedMetaclass',
	#superclass : 'RBMetaclass',
	#category : 'Refactoring-Core-Model',
	#package : 'Refactoring-Core',
	#tag : 'Model'
}

{ #category : 'instances' }
RBTraitedMetaclass class >> instanceTComparableClass [
	"The model of the class side of the existing trait TComparable."

	<sampleInstance>
	^ self existingNamed: #TComparable model: self modelOnWholeSystem
]
