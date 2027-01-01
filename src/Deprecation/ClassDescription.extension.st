Extension { #name : 'ClassDescription' }

{ #category : '*Deprecation' }
ClassDescription >> deprecatedAliases: aCollection [
	"Keep each name of aCollection as a deprecated alias of me, typically my former names, without saying in which Pharo version: such aliases are never rewritten by default (see deprecatedAliases:in:)"

	self deprecatedAliases: aCollection in: nil
]

{ #category : '*Deprecation' }
ClassDescription >> deprecatedAliases: aCollection in: aVersion [
	"Keep each name of aCollection as an alias of me deprecated in aVersion (#Pharo14), typically my former names. Unlike a deprecated subclass, an alias is me: #isKindOf:, #on:do: and #== keep working for code that still uses the old name.
	Reading an alias signals a VariableDeprecation, which follows the deprecation settings and PHEP-0004 as Object>>deprecated:in: does: at the end of its compatibility period, the method reading it is rewritten to use my name."

	aCollection do: [ :each |
		self environment at: each asSymbol ifPresent: [ :global |
			(global == self or: [ (self environment associationAt: each asSymbol) isKindOf: DeprecatedVariable ]) ifFalse: [
				self notify: each , ' is being declared a deprecated alias of ' , self name , ' but a global already exists under this name.' ] ].
		DeprecatedVariable install: each asSymbol for: self version: aVersion ]
]
