Class {
	#name : 'ClyBrowseExtensionPackageCommand',
	#superclass : 'ClyMethodGroupCommand',
	#category : 'Calypso-SystemTools-FullBrowser-Commands-MethodGroups',
	#package : 'Calypso-SystemTools-FullBrowser',
	#tag : 'Commands-MethodGroups'
}

{ #category : 'testing' }
ClyBrowseExtensionPackageCommand class >> canBeExecutedInContext: aToolContext [

	^ aToolContext isExtensionMethodGroupSelected
]

{ #category : 'activation' }
ClyBrowseExtensionPackageCommand class >> fullBrowserContextMenuActivation [
	<classAnnotation>

	^ CmdContextMenuActivation byRootGroupItemFor: ClyMethodGroup asCalypsoItemContext
]

{ #category : 'accessing' }
ClyBrowseExtensionPackageCommand >> defaultMenuItemName [

	^ 'Browse package'
]

{ #category : 'execution' }
ClyBrowseExtensionPackageCommand >> execute [

	methodGroups do: [ :methodGroup |
		ClyFullBrowserMorph openOnPackage: methodGroup package ]
]
