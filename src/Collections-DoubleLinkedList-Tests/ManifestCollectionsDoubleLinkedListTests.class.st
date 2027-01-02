"
I hold the tests of `Collections-DoubleLinkedList`.
"
Class {
	#name : 'ManifestCollectionsDoubleLinkedListTests',
	#superclass : 'PackageManifest',
	#category : 'Collections-DoubleLinkedList-Tests-Manifest',
	#package : 'Collections-DoubleLinkedList-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestCollectionsDoubleLinkedListTests class >> ruleReUsesAddRuleV1FalsePositive [
	^ #(#(#(#RGClassDefinition #(#DoubleLinkedListTest)) #'2020-03-27T12:31:42.565385+01:00') )
]

{ #category : 'code-critics' }
ManifestCollectionsDoubleLinkedListTests class >> ruleUsesAddRuleV1FalsePositive [
	^ #(#(#(#RGClassDefinition #(#DoubleLinkedListTest)) #'2020-06-12T14:46:39.462891+02:00') )
]
