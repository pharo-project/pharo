"
I am the factory of the refactoring changes: I answer a new change for each elementary modification a refactoring can make (`addMethodSource:in:`, `addClassDefinition:`, `removeClassNamed:`, `renameClass:to:`, `addInstanceVariable:to:`, `renamePackage:to:`...) and the composites that group them (`compositeRefactoryChange`, `compositeRefactoryChangeNamed:`).

## Examples

```
ReChangeFactory instanceDefault
```

## Design Rationale

- Changes are created through me rather than by naming their classes, so that another kind of changes can be plugged in one place: the idea is to have another version of the changes that use the atomic class installer.
- I hold no state: I only choose the classes of the changes and their creation messages.

## Usage

1. `ReChangeManager>>#initialize` creates me and keeps me; everybody else gets me from it (`ReChangeManager class>>#changeFactory`, `ReChangeFactory class>>#instance`).
2. Changes and models keep me when they are created (`ReChange>>#initialize`, `RBEntity>>#initialize`): `ReCompositeChange` uses me in its `refactory - changes` methods and `RBNamespace` to create its composite of changes.
3. Tools that build changes themselves ask me for a composite, e.g. `StChangesBrowserPresenter>>#updateChanges`.
"
Class {
	#name : 'ReChangeFactory',
	#superclass : 'Object',
	#category : 'Refactoring-Changes',
	#package : 'Refactoring-Changes'
}

{ #category : 'accessing' }
ReChangeFactory class >> instance [

	^ ReChangeManager instance changeFactory
]

{ #category : 'instances' }
ReChangeFactory class >> instanceDefault [
	"A change factory, as the change manager creates it."

	<sampleInstance>
	^ self new
]

{ #category : 'refactory changes - classes' }
ReChangeFactory >> addClassDefinition: definition [

	^ ReAddClassChange make: definition
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> addClassVariable: variableName to: aClass [

	^ ReAddClassVariableChange add: variableName to: aClass
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> addInstanceVariable: variableName to: aClass [

	^ ReAddInstanceVariableChange add: variableName to: aClass
]

{ #category : 'refactory changes - methods' }
ReChangeFactory >> addMethodSource: sourceCode in: aClass [

	^ ReAddMethodChange compile: sourceCode in: aClass
]

{ #category : 'refactory changes - methods' }
ReChangeFactory >> addMethodSource: sourceCode in: aClass classified: aProtocol [

	^ ReAddMethodChange
		  compile: sourceCode
		  in: aClass
		  classified: aProtocol
]

{ #category : 'refactory changes - packages' }
ReChangeFactory >> addPackageNamed: aString [

	^ ReAddPackageChange addPackageNamed: aString
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> addPoolVariable: variableName to: aClass [

	^ ReAddPoolVariableChange add: variableName to: aClass
]

{ #category : 'refactory changes - protocols' }
ReChangeFactory >> addProtocolNamed: aString in: aClass [

	^ ReAddProtocolChange addProtocolNamed: aString in: aClass
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> addSlot: aSlot to: aClass [
	"A slot its name defines alone is a plain instance variable, added by name"

	aSlot needsFullDefinition ifFalse: [ ^ self addInstanceVariable: aSlot name asString to: aClass ].
	^ (ReAddInstanceVariableChange add: aSlot name asString to: aClass)
		  slot: aSlot;
		  yourself
]

{ #category : 'refactory changes - classes' }
ReChangeFactory >> comment: aComment in: aRBClass [

	^ ReCommentChange comment: aComment in: aRBClass
]

{ #category : 'refactory changes - composites' }
ReChangeFactory >> compositeRefactoryChange [

	^ ReCompositeChange new
]

{ #category : 'refactory changes - composites' }
ReChangeFactory >> compositeRefactoryChangeNamed: name [

	^ ReCompositeChange named: name
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> removeClassNamed: aClassName [

	^ ReRemoveClassChange removeClassName: aClassName
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> removeClassVariable: variableName from: aClass [

	^ ReRemoveClassVariableChange remove: variableName from: aClass
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> removeInstanceVariable: variableName from: aClass [

	^ ReRemoveInstanceVariableChange remove: variableName from: aClass
]

{ #category : 'refactory changes - methods' }
ReChangeFactory >> removeMethod: aSelector from: aClass [

	^ ReRemoveMethodChange remove: aSelector from: aClass
]

{ #category : 'refactory changes - packages' }
ReChangeFactory >> removePackageNamed: aString [

	^ ReRemovePackageChange removePackageNamed: aString
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> removePoolVariable: variableName from: aClass [

	^ ReRemovePoolVariableChange remove: variableName from: aClass
]

{ #category : 'refactory changes - protocols' }
ReChangeFactory >> removeProtocolNamed: aString in: aClass [

	^ ReRemoveProtocolChange removeProtocolNamed: aString in: aClass
]

{ #category : 'refactory changes - classes' }
ReChangeFactory >> renameClass: aRBClass to: newName [

	^ ReRenameClassChange rename: aRBClass name to: newName
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> renameClassVariable: oldName to: newName in: aClass [

	^ ReRenameClassVariableChange rename: oldName to: newName in: aClass
]

{ #category : 'refactory changes - variables' }
ReChangeFactory >> renameInstanceVariable: oldName to: newName in: aClass [

	^ ReRenameInstanceVariableChange rename: oldName to: newName in: aClass
]

{ #category : 'refactory changes - packages' }
ReChangeFactory >> renamePackage: aRBPackage to: newName [

	^ ReRenamePackageChange rename: aRBPackage name to: newName
]

{ #category : 'refactory changes - packages' }
ReChangeFactory >> renamePackageNamed: aRBPackage to: newName [

	^ ReRenamePackageChange rename: aRBPackage to: newName
]

{ #category : 'refactory changes - classes' }
ReChangeFactory >> repackage: aClass in: aPackage tag: aTag [

	^ ReClassRepackagingChange repackage: aClass in: aPackage tag: aTag
]

{ #category : 'refactory changes - methods' }
ReChangeFactory >> selector: aSelector in: aClass classified: aProtocol [

	^ ReMethodProtocolChange
		  selector: aSelector
		  in: aClass
		  classified: aProtocol
]
