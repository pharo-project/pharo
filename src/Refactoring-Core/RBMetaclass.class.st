"
I am the model of the class side of a class in a refactoring model, see `RBAbstractClass`. I share the name of my instance side (I print as `Name class`) and I delegate to it what both sides share: class variables and shared pools.

## Examples

```
RBMetaclass instancePointClass
```

## Usage

`RBNamespace` creates me together with my `RBClass` and answers me for `metaclassNamed:` or for `classNamed:` with a name ending in ` class` (see `RBEntity`). Refactorings also reach me from my instance side (`classSide`).
"
Class {
	#name : 'RBMetaclass',
	#superclass : 'RBAbstractClass',
	#category : 'Refactoring-Core-Model',
	#package : 'Refactoring-Core',
	#tag : 'Model'
}

{ #category : 'instance creation' }
RBMetaclass class >> existingNamed: aSymbol [
	^(self named: aSymbol)
		realName: aSymbol;
		yourself
]

{ #category : 'instance creation' }
RBMetaclass class >> existingNamed: aSymbol model: aRBNamespace [
	^ (self named: aSymbol)
		model: aRBNamespace;
		realName: aSymbol;
		yourself
]

{ #category : 'instances' }
RBMetaclass class >> instancePointClass [
	"The model of the class side of the existing class Point. A refactoring gets it from its model (metaclassNamed:) instead."

	<sampleInstance>
	^ self existingNamed: #Point model: self modelOnWholeSystem
]

{ #category : 'instance creation' }
RBMetaclass class >> named: aSymbol [
	^(self new)
		name: aSymbol;
		yourself
]

{ #category : 'accessing' }
RBMetaclass >> allClassVariableNames [
	^ self instanceSide allClassVariableNames
]

{ #category : 'accessing' }
RBMetaclass >> allPoolDictionaryNames [
	^ self instanceSide allPoolDictionaryNames
]

{ #category : 'accessing' }
RBMetaclass >> classSide [
	"Return the metaclass of the couple class/metaclass. Useful to avoid explicit test."

	^ self
]

{ #category : 'accessing' }
RBMetaclass >> classVariableNames [

	^ self instanceSide classVariableNames
]

{ #category : 'testing' }
RBMetaclass >> directlyDefinesClassVariable: aString [

	^ self instanceSide directlyDefinesClassVariable: aString
]

{ #category : 'testing' }
RBMetaclass >> directlyDefinesPoolDictionary: aString [
	^ self instanceSide directlyDefinesPoolDictionary: aString
]

{ #category : 'testing' }
RBMetaclass >> isManifest [

	^ self instanceSide isManifest
]

{ #category : 'testing' }
RBMetaclass >> isMeta [
	^true
]

{ #category : 'accessing' }
RBMetaclass >> packageName [

	^ model ifNotNil: [ self instanceSide packageName ]
]

{ #category : 'printing' }
RBMetaclass >> printOn: aStream [
	super printOn: aStream.
	aStream nextPutAll: ' class'
]

{ #category : 'accessing' }
RBMetaclass >> realName: aSymbol [
	self realClass: (self model environment at: aSymbol) classSide
]
