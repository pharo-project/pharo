"
I build extensions: classes that add to another class, the one they extend.

I apply when the superclass of the metaclass is `Extension`, as `ShiftClassBuilder>>#beExtension` sets it. The class that an extension extends is data that I add to its definition: `ShClassDefinition>>#extendedClass`.
"
Class {
	#name : 'ShExtensionBuilderEnhancer',
	#superclass : 'ShDefaultBuilderEnhancer',
	#instVars : [
		'builder'
	],
	#category : 'Shift-ClassBuilder-Builder',
	#package : 'Shift-ClassBuilder',
	#tag : 'Builder'
}

{ #category : 'testing' }
ShExtensionBuilderEnhancer class >> isApplicableFor: aBuilder [

	aBuilder metaSuperclass = Extension ifTrue: [ ^ true ].
	aBuilder oldClass class superclass = Extension ifTrue: [ ^ true ].

	^ false
]

{ #category : 'reading' }
ShExtensionBuilderEnhancer class >> readInstanceSideOf: aClass into: aDefinition [
	"An extension knows the class it extends"

	aClass isExtension ifTrue: [ aDefinition extendedClass: aClass extendedClass ]
]

{ #category : 'class modifications' }
ShExtensionBuilderEnhancer >> beforeReplacingClass: aClassChange [
	"A new version of an extension keeps the packages that import the extension it replaces"

	aClassChange newClass userPackages addAll: aClassChange oldClass userPackages
]

{ #category : 'events' }
ShExtensionBuilderEnhancer >> classCreated: x [

	"self halt."
]

{ #category : 'events' }
ShExtensionBuilderEnhancer >> configureClass: newClass superclass: superclass withLayoutType: layoutType slots: slots [

	super configureClass: newClass superclass: superclass withLayoutType: layoutType slots: slots.
	newClass extendedClass: builder extendedClass
]

{ #category : 'events' }
ShExtensionBuilderEnhancer >> initializeBuilder: aBuilder [
	super initializeBuilder: aBuilder.

	builder := aBuilder.
]
