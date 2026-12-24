"
I am a driver to remove methods and the ones overriding them in the subclasses.

I ask the user what to do when the methods are still used, like my superclass. By default I also preview the changes, because the user does not see which subclasses override the selected methods.
"
Class {
	#name : 'ReRemoveMethodsInHierarchyDriver',
	#superclass : 'ReRemoveMethodDriver',
	#category : 'Refactoring-UI-Drivers',
	#package : 'Refactoring-UI',
	#tag : 'Drivers'
}

{ #category : 'accessing' }
ReRemoveMethodsInHierarchyDriver class >> driverName [

	^ 'Remove method(s) and the ones in subclasses'
]

{ #category : 'accessing' }
ReRemoveMethodsInHierarchyDriver class >> shouldPreviewChangesByDefault [

	^ true
]

{ #category : 'testing' }
ReRemoveMethodsInHierarchyDriver >> hasFailedBehaviorPreservingPreconditions [
	"I do not ask for all the breaking change preconditions of the refactoring: they include #checkSuperMethods, which opens its own dialogs, one by method, instead of answering a condition that I can show."

	haveNoSenders := refactoring preconditionHaveNoSenders.
	^ haveNoSenders check not
]

{ #category : 'configuration' }
ReRemoveMethodsInHierarchyDriver >> refactoringClass [

	^ ReRemoveMethodsInHierarchyRefactoring
]

{ #category : 'utilities' }
ReRemoveMethodsInHierarchyDriver >> refactoringScopeOn: aScope [
	"The senders and the overrides can be out of the scope of the browser, for example in another package. The scopes are still used by the preview."

	^ RBNamespace instanceOnWholeSystem
]
