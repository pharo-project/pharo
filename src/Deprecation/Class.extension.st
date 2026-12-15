Extension { #name : 'Class' }

{ #category : '*Deprecation' }
Class >> superclassNameForDefinition [
	"The name my definition gives my superclass. A definition may name it by a deprecated alias: I keep that name while the alias still names my superclass, so saving my definition does not rename it during the compatibility period of the alias. See ShiftClassBuilder>>recordSuperclassAlias"

	| alias |
	alias := self propertyAt: #superclassAlias ifAbsent: [ ^ self superclass name ].
	^ ((self environment includesKey: alias)
		   and: [ (self environment associationAt: alias) isDeprecated
		   and: [ (self environment at: alias) == self superclass ] ])
		  ifTrue: [ alias ]
		  ifFalse: [ self superclass name ]
]
