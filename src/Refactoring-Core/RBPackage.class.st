"
I am the model of a package in a refactoring model. I know my `name` and the real package (`realPackage`, nil for a package that a refactoring adds).

## Examples

```
RBPackage instanceKernel
```

## Usage

`RBNamespace` creates me and answers me for `packageNamed:` (see `RBEntity`): it creates me with `existingNamed:model:`, also for a package added by a refactoring (`addPackageNamed:`), in which case my `realPackage` is nil. Package refactorings (add, remove, rename a package, move classes between packages) change me through the namespace, which records the changes.
"
Class {
	#name : 'RBPackage',
	#superclass : 'RBEntity',
	#instVars : [
		'model',
		'name',
		'realPackage'
	],
	#category : 'Refactoring-Core-Model',
	#package : 'Refactoring-Core',
	#tag : 'Model'
}

{ #category : 'instance creation' }
RBPackage class >> existingNamed: aSymbol [
	^(self named: aSymbol)
		realPackageFor: aSymbol;
		yourself
]

{ #category : 'instance creation' }
RBPackage class >> existingNamed: aSymbol model: aRBNamespace [
	^ (self named: aSymbol)
		model: aRBNamespace;
		realPackageFor: aSymbol;
		yourself
]

{ #category : 'instances' }
RBPackage class >> instanceKernel [
	"The model of the existing package Kernel."

	<sampleInstance>
	^ self existingNamed: #Kernel model: self modelOnWholeSystem
]

{ #category : 'instance creation' }
RBPackage class >> named: aSymbol [
	^(self new)
		name: aSymbol;
		yourself
]

{ #category : 'accessing' }
RBPackage >> model [

	^ model
]

{ #category : 'accessing' }
RBPackage >> model: anObject [

	model := anObject
]

{ #category : 'accessing' }
RBPackage >> name [

	^ name
]

{ #category : 'accessing' }
RBPackage >> name: anObject [

	name := anObject
]

{ #category : 'accessing' }
RBPackage >> realPackage [

	^ realPackage
]

{ #category : 'accessing' }
RBPackage >> realPackage: anObject [

	realPackage := anObject
]

{ #category : 'accessing' }
RBPackage >> realPackageFor: aSymbol [

	self realPackage: (self model environment packageAt: aSymbol ifAbsent: [nil])
]

{ #category : 'accessing' }
RBPackage >> visibleSelectorForSymbol: aSymbol [

	^ realPackage
		ifNotNil: [ realPackage visibleSelectorForSymbol: aSymbol ]
		ifNil: [ aSymbol ]
]
