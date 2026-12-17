"
Example for a pakage node
"
Class {
	#name : 'PackageNodeExample',
	#superclass : 'PackageAbstractNodeExample',
	#category : 'Morphic-Deprecated',
	#package : 'Morphic-Deprecated'
}

{ #category : 'converting' }
PackageNodeExample >> asString [
	^ self item packageName
]

{ #category : 'accessing' }
PackageNodeExample >> childNodeClassFromItem: anItem [
	^  PackageClassNodeExample
]

{ #category : 'accessing' }
PackageNodeExample >> childrenItems [
	^ self item classes
]
