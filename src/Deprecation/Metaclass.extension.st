Extension { #name : 'Metaclass' }

{ #category : '*Deprecation' }
Metaclass >> superclassNameForDefinition [
	"The name my definition gives my superclass: the class side of the name the definition of my instance gives its superclass (see Class>>superclassNameForDefinition)"

	^ self instanceSide superclass
		  ifNil: [ self superclass name ]
		  ifNotNil: [ self instanceSide superclassNameForDefinition , ' class' ]
]
