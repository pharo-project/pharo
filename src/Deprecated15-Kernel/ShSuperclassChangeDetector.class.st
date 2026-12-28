"
I am not used anymore: see ShAbstractChangeDetector.

I also keep my alias ShSuperclassChangedDetector, deprecated in Pharo 12.
"
Class {
	#name : 'ShSuperclassChangeDetector',
	#superclass : 'ShAbstractInstanceSideClassChangeDetector',
	#category : 'Deprecated15-Kernel',
	#package : 'Deprecated15-Kernel'
}

{ #category : 'class initialization' }
ShSuperclassChangeDetector class >> initialize [

	self deprecatedAliases: { #ShSuperclassChangedDetector } in: #Pharo12
]
