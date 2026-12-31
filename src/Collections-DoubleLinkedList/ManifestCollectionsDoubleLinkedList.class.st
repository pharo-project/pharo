"
I hold a list whose elements know the next one and the previous one, so that a link is removed without walking through the list.
`DoubleLinkedList` is the list, and `DoubleLink` wraps a value stored in it.

## Interactions with other packages

*Used by*: `System-Caching`, to order the entries of its caches, and `System-Finalization`, to keep the objects to finalize.
"
Class {
	#name : 'ManifestCollectionsDoubleLinkedList',
	#superclass : 'PackageManifest',
	#category : 'Collections-DoubleLinkedList-Manifest',
	#package : 'Collections-DoubleLinkedList',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestCollectionsDoubleLinkedList class >> ruleCollectionProtocolRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#DoubleLinkedList #addAll: #false)) #'2020-11-13T21:03:12.373876+01:00') #(#(#RGMethodDefinition #(#DoubleLinkedList #collect: #false)) #'2020-11-13T21:03:27.372294+01:00') )
]

{ #category : 'code-critics' }
ManifestCollectionsDoubleLinkedList class >> ruleLiteralArrayContainsSuspiciousTrueFalseOrNilRuleV1FalsePositive [
	^ #(#(#(#RGMetaclassDefinition #(#'ManifestCollectionsDoubleLinkedList class' #ManifestCollectionsDoubleLinkedList)) #'2022-12-30T04:35:42.465732+01:00') )
]

{ #category : 'code-critics' }
ManifestCollectionsDoubleLinkedList class >> ruleNotEliminationRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#DoubleLinkedList #isNotEmpty #false)) #'2022-12-30T04:35:00.58632+01:00') )
]
