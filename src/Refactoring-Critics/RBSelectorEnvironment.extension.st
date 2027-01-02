Extension { #name : 'RBSelectorEnvironment' }

{ #category : '*Refactoring-Critics' }
RBSelectorEnvironment >> smallLintCritics [

	| array |
	array := OrderedCollection new.
	self classes do: [ :class | self methodsForClass: class do: [ :method | array add: method ] ].
	^ array
]
