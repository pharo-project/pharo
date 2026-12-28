"
I represent the whole definition of a class: what a class definition says in the fluid syntax, and what the class builder needs to build or to rebuild the class.

`ShiftClassBuilder` keeps what it builds in me, and its accessors change me. `ShClassDefinition class>>#fromClass:` reads the definition of an existing class. It is the only place of the class builder that reads a class definition.

## Extension data

A package that extends the class builder, such as Traits, adds its data to a definition with accessors in its own package, kept with `extensionAt:put:`. Its builder enhancer reads them from an existing class in `ShDefaultBuilderEnhancer class>>#readInstanceSideOf:into:` and `ShDefaultBuilderEnhancer class>>#readClassSideOf:into:`. I do not know these packages.

## Usage

- I am mutable. `ShiftClassBuilder>>#definition:` copies the definition it is given.
- The slots and the class variables I read are copies: I never share them with the class. A copy of me has its own copies, so that two classes built from one definition share none.
- `=` answers whether two definitions build the same class, with the same package, tag, comment, environments and alias of the superclass. Slots and class variables are compared with `hasSameDefinitionAs:`, because `=` on slots also compares the index of an installed slot. Class variables are compared in any order. The value of a class variable is not part of the definition.
- A package, a comment or a comment stamp that is nil is not given: the class keeps its own when it is rebuilt. `=` compares nil as any other value; `hasSameStructureAs:` ignores the package, the tag, the comment, the stamp, the environments and the alias of the superclass.

## Variables

### Instance variables

- **name** (`Symbol`): the name of the class. nil for an anonymous class.
- **superclass** (`Class`): the superclass, when it was given as a class. nil for a root class, or when only its name is known.
- **superclassName** (`Symbol`): the name of the superclass. When `superclass` is nil, it is looked up in the build environment.
- **superclassBinding** (`GlobalVariable`): the global that the definition names the superclass by. It differs from the name of the superclass when it is a deprecated alias. nil when only the superclass was given.
- **metaSuperclass** (`Class`): the superclass of the metaclass, set only when the superclass does not imply it, for a trait or an extension. When nil, it is the class of the superclass, or `Class` for a root class.
- **layoutClass** (`Class`): the layout class. `FixedLayout` when nil.
- **slots** (`Array` of `Slot`): the slots the class defines.
- **classSlots** (`Array` of `Slot`): the slots its metaclass defines.
- **classVariables** (`Array` of `ClassVariable`): the class variables.
- **sharedPools** (`Array` of `Symbol`): the names of the shared pools.
- **package** (`String`): the name of the package. nil for a class that is not packaged, or when a fluid definition does not give it.
- **tag** (`String`): the name of the package tag. nil for the root tag.
- **comment** (`String`): the class comment. nil when not given.
- **commentStamp** (`String`): the stamp of the class comment. nil when not given.
- **installingEnvironment** (`SystemEnvironment`): where the class is installed. The build environment when nil.
- **buildEnvironment** (`SystemEnvironment`): where the superclass, the pools and the layout class are looked up.
- **extensionData** (`Dictionary`): the data that the extensions of the class builder add, by key.
"
Class {
	#name : 'ShClassDefinition',
	#superclass : 'Object',
	#instVars : [
		'name',
		'superclass',
		'superclassName',
		'superclassBinding',
		'metaSuperclass',
		'layoutClass',
		'slots',
		'classSlots',
		'classVariables',
		'sharedPools',
		'package',
		'tag',
		'comment',
		'commentStamp',
		'installingEnvironment',
		'buildEnvironment',
		'extensionData'
	],
	#category : 'Shift-ClassBuilder-Builder',
	#package : 'Shift-ClassBuilder',
	#tag : 'Builder'
}

{ #category : 'instance creation' }
ShClassDefinition class >> fromClass: aClass [
	"Answer the definition of aClass, everything included. It is the one place that reads a class into a definition"

	^ self new
		  readFrom: aClass;
		  yourself
]

{ #category : 'comparing' }
ShClassDefinition >> = anObject [
	"Answer whether anObject defines the same class, with the same metadata"

	self == anObject ifTrue: [ ^ true ].
	self class = anObject class ifFalse: [ ^ false ].
	^ (self hasSameStructureAs: anObject) and: [ self hasSameMetadataAs: anObject ]
]

{ #category : 'accessing' }
ShClassDefinition >> allSlots [
	"The slots of the superclass, then mine. Not the slots that builder enhancers add, such as the slots of the traits"

	^ (self superclass ifNil: [ #(  ) ] ifNotNil: [ :aClass | aClass allSlots ]) , slots
]

{ #category : 'accessing' }
ShClassDefinition >> buildEnvironment [
	"The environment where the superclass and the layout class are looked up by their name"

	^ buildEnvironment
]

{ #category : 'accessing' }
ShClassDefinition >> buildEnvironment: anEnvironment [

	buildEnvironment := anEnvironment
]

{ #category : 'accessing' }
ShClassDefinition >> classNamed: aSymbol [

	^ buildEnvironment at: aSymbol ifAbsent: [ nil ]
]

{ #category : 'accessing' }
ShClassDefinition >> classSlots [

	^ classSlots
]

{ #category : 'accessing' }
ShClassDefinition >> classSlots: aCollection [
	"A collection of slots or of their names"

	classSlots := aCollection collect: [ :slot | self own: slot asSlot ] as: Array
]

{ #category : 'accessing' }
ShClassDefinition >> classVariables [

	^ classVariables
]

{ #category : 'accessing' }
ShClassDefinition >> classVariables: aCollection [
	"A collection of class variables or of their names"

	classVariables := aCollection collect: [ :variable | self own: variable asClassVariable ] as: Array
]

{ #category : 'accessing' }
ShClassDefinition >> comment [

	^ comment
]

{ #category : 'accessing' }
ShClassDefinition >> comment: aString [
	"The installer keeps the comment of the class when it is nil"

	comment := aString
]

{ #category : 'accessing' }
ShClassDefinition >> commentStamp [

	^ commentStamp
]

{ #category : 'accessing' }
ShClassDefinition >> commentStamp: aString [

	commentStamp := aString
]

{ #category : 'accessing - extensions' }
ShClassDefinition >> extendedClass [
	"The class that an extension extends (see Extension), nil for a class or a trait"

	^ self extensionAt: #extendedClass ifAbsent: [ nil ]
]

{ #category : 'accessing - extensions' }
ShClassDefinition >> extendedClass: aClass [

	aClass ifNil: [ self removeExtensionAt: #extendedClass ] ifNotNil: [ self extensionAt: #extendedClass put: aClass ]
]

{ #category : 'accessing - extensions' }
ShClassDefinition >> extensionAt: aSymbol ifAbsent: aBlock [
	"The data stored under aSymbol by a package that extends the class builder, such as the trait compositions of the Traits package"

	^ extensionData at: aSymbol ifAbsent: aBlock
]

{ #category : 'accessing - extensions' }
ShClassDefinition >> extensionAt: aSymbol put: aValue [
	"aValue must be a value compared with =. A package should not store a default value: two definitions that mean the same must be equal"

	^ extensionData at: aSymbol put: aValue
]

{ #category : 'private' }
ShClassDefinition >> extensionData [

	^ extensionData
]

{ #category : 'comparing' }
ShClassDefinition >> hasSameExtensionDataAs: aDefinition [
	"Answer whether aDefinition has the same data of the extensions of the class builder, such as the trait compositions"

	^ extensionData = aDefinition extensionData
]

{ #category : 'comparing' }
ShClassDefinition >> hasSameMetadataAs: aDefinition [
	"Answer whether aDefinition has the same package, tag, comment, comment stamp, environments and alias of the superclass. They do not change the class itself. A package, a comment or a stamp that is not given (nil) differs from a given one, although the class keeps its own when it is built"

	(self name: package isSameAs: aDefinition package) ifFalse: [ ^ false ].
	(self name: tag isSameAs: aDefinition tag) ifFalse: [ ^ false ].
	comment = aDefinition comment ifFalse: [ ^ false ].
	commentStamp = aDefinition commentStamp ifFalse: [ ^ false ].
	self superclassAlias == aDefinition superclassAlias ifFalse: [ ^ false ].
	^ self installingEnvironment == aDefinition installingEnvironment and: [ buildEnvironment == aDefinition buildEnvironment ]
]

{ #category : 'comparing' }
ShClassDefinition >> hasSameStructureAs: aDefinition [
	"Answer whether aDefinition defines the same class, metadata aside: name, superclass and metaclass superclass (by name: a new version of the superclass is the same superclass), layout, slots, class slots and class variables (by definition: Slot>>#= compares only the kind and the name; class variables in any order), shared pools and extension data"

	name = aDefinition name ifFalse: [ ^ false ].
	superclassName = aDefinition superclassName ifFalse: [ ^ false ].
	self metaSuperclass name = aDefinition metaSuperclass name ifFalse: [ ^ false ].
	self layoutClass = aDefinition layoutClass ifFalse: [ ^ false ].
	(self variables: slots haveSameDefinitionAs: aDefinition slots) ifFalse: [ ^ false ].
	(self variables: classSlots haveSameDefinitionAs: aDefinition classSlots) ifFalse: [ ^ false ].
	(self variables: (self sortedByName: classVariables) haveSameDefinitionAs: (self sortedByName: aDefinition classVariables)) ifFalse: [ ^ false ].
	sharedPools = aDefinition sharedPools ifFalse: [ ^ false ].
	^ extensionData = aDefinition extensionData
]

{ #category : 'comparing' }
ShClassDefinition >> hash [

	^ name hash bitXor: superclassName hash
]

{ #category : 'initialization' }
ShClassDefinition >> initialize [

	super initialize.
	superclassName := #Object.
	slots := #(  ).
	classSlots := #(  ).
	classVariables := #(  ).
	sharedPools := #(  ).
	buildEnvironment := self class environment.
	extensionData := Dictionary new
]

{ #category : 'accessing' }
ShClassDefinition >> installingEnvironment [
	"The environment where the class is installed, the build environment unless it was given"

	^ installingEnvironment ifNil: [ buildEnvironment ]
]

{ #category : 'accessing' }
ShClassDefinition >> installingEnvironment: anEnvironment [

	installingEnvironment := anEnvironment
]

{ #category : 'accessing' }
ShClassDefinition >> layoutClass [

	^ layoutClass ifNil: [ self classNamed: #FixedLayout ]
]

{ #category : 'accessing' }
ShClassDefinition >> layoutClass: aLayoutClass [

	layoutClass := aLayoutClass
]

{ #category : 'accessing' }
ShClassDefinition >> metaSuperclass [
	"The superclass of the metaclass: the metaclass of the superclass, or Class for a root, unless it was given (a trait, an extension)"

	^ metaSuperclass ifNil: [ self superclass ifNil: [ Class ] ifNotNil: [ :aClass | aClass class ] ]
]

{ #category : 'accessing' }
ShClassDefinition >> metaSuperclass: aClass [

	metaSuperclass := aClass
]

{ #category : 'accessing' }
ShClassDefinition >> name [

	^ name
]

{ #category : 'accessing' }
ShClassDefinition >> name: aSymbol [
	"Signal InvalidGlobalName if aSymbol cannot be the name of a class"

	name := aSymbol.
	self validateName
]

{ #category : 'private' }
ShClassDefinition >> name: aStringOrNil isSameAs: anotherStringOrNil [
	"Package and tag names are given as strings or as symbols"

	aStringOrNil ifNil: [ ^ anotherStringOrNil isNil ].
	^ anotherStringOrNil isNotNil and: [ aStringOrNil asString = anotherStringOrNil asString ]
]

{ #category : 'private' }
ShClassDefinition >> own: aVariable [
	"A slot or a class variable installed in a class belongs to it: I take a copy, as building a class with the variable itself would change it in the class that has it, for example when a class is redefined with its own slots and new ones"

	^ aVariable owningClass ifNil: [ aVariable ] ifNotNil: [ aVariable copy ]
]

{ #category : 'accessing' }
ShClassDefinition >> package [

	^ package
]

{ #category : 'accessing' }
ShClassDefinition >> package: aString [
	"The name of the package. The class is left unpackaged when it is nil"

	package := aString
]

{ #category : 'copying' }
ShClassDefinition >> postCopy [
	"A copy builds its own class: it must not share a slot or a class variable, which belong to the class they are installed in"

	super postCopy.
	slots := slots collect: [ :slot | slot copy ].
	classSlots := classSlots collect: [ :slot | slot copy ].
	classVariables := classVariables collect: [ :variable | variable copy ].
	sharedPools := sharedPools copy.
	extensionData := extensionData copy
]

{ #category : 'printing' }
ShClassDefinition >> printOn: aStream [

	super printOn: aStream.
	aStream
		nextPut: $(;
		print: name;
		nextPut: $)
]

{ #category : 'reading' }
ShClassDefinition >> readClassSideFrom: aClass [
	"Read the class side of aClass: its slots, copied, and the data of the builder enhancers"

	self classSlots: (aClass class localSlots collect: [ :slot | slot copy ]).
	ShDefaultBuilderEnhancer allSubclassesDo: [ :enhancerClass | enhancerClass readClassSideOf: aClass into: self ]
]

{ #category : 'reading' }
ShClassDefinition >> readFrom: aClass [
	"Read the whole definition of aClass. Its name is not validated: it is the name of an existing class, and reading the definition of Object must not warn that Object is redefined"

	name := aClass getName.
	self
		readInstanceSideFrom: aClass;
		readClassSideFrom: aClass;
		comment: aClass comment;
		commentStamp: aClass commentStamp;
		installingEnvironment: aClass environment
]

{ #category : 'reading' }
ShClassDefinition >> readInstanceSideFrom: aClass [
	"Read the instance side of aClass: superclass, layout, slots, class variables, shared pools, package, tag, and the data of the builder enhancers. The slots and the class variables are copies: the ones of aClass belong to it. The superclass of the metaclass is kept only when the superclass does not imply it, as for a trait, so that changing the superclass of a root class later gives the right metaclass. An unpackaged class has no package"

	self
		superclass: aClass superclass;
		layoutClass: aClass classLayout class;
		slots: (aClass localSlots collect: [ :slot | slot copy ]);
		classVariables: (aClass classVariables collect: [ :variable | variable copy ]);
		sharedPools: aClass sharedPools.
	self superclassBinding: (aClass propertyAt: #superclassBinding ifAbsent: [ nil ]).
	aClass class superclass == self metaSuperclass ifFalse: [ self metaSuperclass: aClass class superclass ].
	aClass package ifNotNil: [ :aPackage | aPackage isUndefined ifFalse: [ self package: aPackage name ] ].
	aClass packageTag ifNotNil: [ :aTag | aTag isRoot ifFalse: [ self tag: aTag name ] ].
	ShDefaultBuilderEnhancer allSubclassesDo: [ :enhancerClass | enhancerClass readInstanceSideOf: aClass into: self ]
]

{ #category : 'accessing - extensions' }
ShClassDefinition >> removeExtensionAt: aSymbol [

	extensionData removeKey: aSymbol ifAbsent: [ ]
]

{ #category : 'replacing' }
ShClassDefinition >> replaceClasses: aDictionary [
	"Refer to the replacement of the classes that aDictionary maps, when a class modification replaces them: the superclass, and the classes in the data of the builder enhancers, such as the traits"

	superclass ifNotNil: [ :aClass | aDictionary at: aClass ifPresent: [ :replacement | self superclass: replacement ] ].
	ShDefaultBuilderEnhancer allSubclassesDo: [ :enhancerClass | enhancerClass replaceClasses: aDictionary in: self ]
]

{ #category : 'accessing' }
ShClassDefinition >> sharedPools [
	"The names of the shared pools"

	^ sharedPools
]

{ #category : 'accessing' }
ShClassDefinition >> sharedPools: aCollectionOrString [
	"A collection of pools or of their names, or a string of names separated by spaces"

	| pools |
	pools := aCollectionOrString isString ifTrue: [ aCollectionOrString substrings: ' ' ] ifFalse: [ aCollectionOrString ].
	sharedPools := pools collect: [ :pool | pool isString ifTrue: [ pool asSymbol ] ifFalse: [ pool name asSymbol ] ] as: Array
]

{ #category : 'accessing' }
ShClassDefinition >> slots [
	"The slots of the class, without the inherited ones and the ones of its traits"

	^ slots
]

{ #category : 'accessing' }
ShClassDefinition >> slots: aCollection [
	"A collection of slots or of their names"

	slots := aCollection collect: [ :slot | self own: slot asSlot ] as: Array
]

{ #category : 'private' }
ShClassDefinition >> sortedByName: variables [

	^ variables asArray sorted: [ :variable :anotherVariable | variable name <= anotherVariable name ]
]

{ #category : 'accessing' }
ShClassDefinition >> superclass [
	"The superclass when it was given, else the class named superclassName in the build environment"

	^ superclass ifNil: [ superclassName ifNotNil: [ self classNamed: superclassName ] ]
]

{ #category : 'accessing' }
ShClassDefinition >> superclass: aClass [

	superclass := aClass.
	superclassName := aClass ifNotNil: [ aClass name ]
]

{ #category : 'accessing' }
ShClassDefinition >> superclassAlias [
	"The deprecated alias that the definition names the superclass by, or nil when it names it by its own name or gives only the superclass"

	^ (superclassBinding isNotNil and: [ superclassBinding isDeprecated ]) ifTrue: [ superclassBinding ] ifFalse: [ nil ]
]

{ #category : 'accessing' }
ShClassDefinition >> superclassBinding [
	"The global the definition names the superclass by, or nil when the definition gives only the superclass"

	^ superclassBinding
]

{ #category : 'accessing' }
ShClassDefinition >> superclassBinding: aBinding [
	"The class keeps it when it is a deprecated alias of the superclass (see ShiftClassInstaller>>#recordSuperclassBindingIn:)"

	superclassBinding := aBinding
]

{ #category : 'accessing' }
ShClassDefinition >> superclassName [

	^ superclassName
]

{ #category : 'accessing' }
ShClassDefinition >> superclassName: aSymbol [
	"The superclass given before is forgotten: it is looked up by its name when needed"

	superclass := nil.
	superclassName := aSymbol ifNotNil: [ aSymbol asSymbol ]
]

{ #category : 'accessing' }
ShClassDefinition >> tag [

	^ tag
]

{ #category : 'accessing' }
ShClassDefinition >> tag: aString [
	"The name of the package tag. The class is in the root tag of its package when it is nil"

	tag := aString
]

{ #category : 'private' }
ShClassDefinition >> validateName [
	"The rules of a class name. A definition without a name is the definition of an anonymous class"

	name ifNil: [ ^ self ].

	"I try to convert to symbol, if there is an error the next guard will catch it"
	[ name := name asSymbol ] on: Error do: [ ].

	name isSymbol ifFalse: [ InvalidGlobalName signal: 'Global names should be symbols' for: name ].

	name isValidGlobalName ifFalse: [
		InvalidGlobalName
			signal:
			'Class name is not a valid global name. It must start with uppercase letter and continue with alphanumeric characters or underscore. Default names used in class or trait templates are not allowed.'
			for: name ].

	DangerousClassNotifier check: name
]

{ #category : 'private' }
ShClassDefinition >> variables: aCollection haveSameDefinitionAs: anotherCollection [

	aCollection size = anotherCollection size ifFalse: [ ^ false ].
	aCollection with: anotherCollection do: [ :variable :otherVariable | (variable hasSameDefinitionAs: otherVariable) ifFalse: [ ^ false ] ].
	^ true
]
