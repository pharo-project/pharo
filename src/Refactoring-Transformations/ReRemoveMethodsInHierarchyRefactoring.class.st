"
I am a refactoring for removing methods and the ones overriding them in the subclasses.

I add the overrides to the methods to remove, and then I behave like my superclass. The methods that a subclass gets from a trait are not removed: they belong to the trait.

Example
-------
Script
```
(ReRemoveMethodsInHierarchyRefactoring
		selectors: #(#msg4)
		from: RBSharedPoolForTestData) execute
```
"
Class {
	#name : 'ReRemoveMethodsInHierarchyRefactoring',
	#superclass : 'ReRemoveMethodsRefactoring',
	#category : 'Refactoring-Transformations',
	#package : 'Refactoring-Transformations'
}

{ #category : 'initialization' }
ReRemoveMethodsInHierarchyRefactoring >> classSelectorMapping: classSelectorMappingList [

	super classSelectorMapping: (self withOverridesInSubclasses: classSelectorMappingList)
]

{ #category : 'private' }
ReRemoveMethodsInHierarchyRefactoring >> withOverridesInSubclasses: classSelectorMappingList [
	"The same method can be found twice, when the list has a method and one of its overrides, but it should be removed only once."

	| pairs |
	pairs := OrderedCollection new.
	classSelectorMappingList do: [ :pair |
		| class |
		class := self model classObjectFor: pair key.
		pairs addIfNotPresent: class -> pair value.
		class allSubclasses do: [ :subclass |
			(subclass directlyDefinesLocalMethod: pair value) ifTrue: [ pairs addIfNotPresent: subclass -> pair value ] ] ].
	^ pairs
]
