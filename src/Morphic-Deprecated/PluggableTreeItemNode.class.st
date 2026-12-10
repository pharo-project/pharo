"
Tree item for PluggableTreeMorph.
"
Class {
	#name : 'PluggableTreeItemNode',
	#superclass : 'ListItemWrapper',
	#category : 'Morphic-Deprecated',
	#package : 'Morphic-Deprecated'
}

{ #category : 'accessing' }
PluggableTreeItemNode >> acceptDroppingObject: anotherItem [
	^model dropNode: anotherItem on: self
]

{ #category : 'converting' }
PluggableTreeItemNode >> asString [
	^model printNode: self
]

{ #category : 'accessing' }
PluggableTreeItemNode >> balloonText [
	^model balloonTextForNode: self
]

{ #category : 'testing' }
PluggableTreeItemNode >> canBeDragged [
	^model isDraggableNode: self
]

{ #category : 'accessing' }
PluggableTreeItemNode >> contents [
	^model contentsOfNode: self
]

{ #category : 'testing' }
PluggableTreeItemNode >> hasContents [
	^model hasNodeContents: self
]

{ #category : 'accessing' }
PluggableTreeItemNode >> icon [
	^model iconOfNode: self
]

{ #category : 'accessing' }
PluggableTreeItemNode >> wantsDroppedObject: anotherItem [
	^model wantsDroppedNode: anotherItem on: self
]
