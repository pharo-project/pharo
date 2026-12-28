"
I can generate classes without registering in the environment.
I should not be accessed directly, but by the accessor in Smalltalk or in  the classes.

I have exactly the same interface than the main class installer.
"
Class {
	#name : 'ShiftAnonymousClassInstaller',
	#superclass : 'ShiftClassInstaller',
	#category : 'Shift-ClassBuilder-Installer',
	#package : 'Shift-ClassBuilder',
	#tag : 'Installer'
}

{ #category : 'notifications' }
ShiftAnonymousClassInstaller >> announceModificationOf: aClass from: anAnnouncementCopy [
	"An anonymous class is not announced, as in #notifyChanges"
]

{ #category : 'building' }
ShiftAnonymousClassInstaller >> bindMethodsOf: aClass [
	"An anonymous class has no binding in the environment"

	
]

{ #category : 'accessing' }
ShiftAnonymousClassInstaller >> comment: newClass [
]

{ #category : 'building' }
ShiftAnonymousClassInstaller >> installInEnvironment: newClass [
	^ self
]

{ #category : 'building' }
ShiftAnonymousClassInstaller >> installSubclassInSuperclass: newClass [
]

{ #category : 'notifications' }
ShiftAnonymousClassInstaller >> notifyChanges [
]

{ #category : 'building' }
ShiftAnonymousClassInstaller >> storeSourceCodeOf: aClass [

	"Nothing"
]

{ #category : 'notifications' }
ShiftAnonymousClassInstaller >> updatePackage: newClass [
]
