Extension { #name : 'CmdCommand' }

{ #category : '*Commander-Spec2-Compatibility' }
CmdCommand class >> defaultHelp [
	^ self defaultMenuItemName
]

{ #category : '*Commander-Spec2-Compatibility' }
CmdCommand >> application [

	^ StPharoApplication current
]

{ #category : '*Commander-Spec2-Compatibility' }
CmdCommand >> confirm: aString [

	^ self application confirm:  aString
]

{ #category : '*Commander-Spec2-Compatibility' }
CmdCommand >> specUIManager [

	^ SpAlertDialog new
]
