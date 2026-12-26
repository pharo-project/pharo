"
I am a driver to remove methods and the ones overriding them in the subclasses.

I ask the user what to do when the methods are still used, like my superclass. By default I also preview the changes, because the user does not see which subclasses override the selected methods. I always work on the whole image, whatever the scope of the browser is.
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

{ #category : 'initialization' }
ReRemoveMethodsInHierarchyDriver >> scopes: refactoringScopes methods: aMethods [
	"I ignore the scopes of the browser: an override kept because it is out of the scope could call the removed method with super."

	super scopes: { RBBrowserEnvironment default } methods: aMethods
]
