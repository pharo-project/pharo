"
```
Object < #MyClass
	layout: FixedLayout;
	uses: {};
	slots: {};
	sharedVariables: {};
	sharedPools: {};
	tag: '' ;
	package: 'FluidClassDefinition-Printer-UnderDev'
```

is the template definition for the fluid syntax


This is the fluid definition of the current class :).

```
ClassDefinitionPrinter < #FluidClassDefinitionPrinter
	tag: 'Printer-UnderDev';
	package: 'FluidClassDefinition'
```

You can also configure it to display empty slots.

``` 
ClassDefinitionPrinter displayEmptySlots: true
```


"
Class {
	#name : 'FluidClassDefinitionPrinter',
	#superclass : 'ClassDefinitionPrinter',
	#category : 'ClassDefinitionPrinters',
	#package : 'ClassDefinitionPrinters'
}

{ #category : 'definition double dispatch API' }
FluidClassDefinitionPrinter >> classDefinitionString [

	"Next step
		- some of the methods defined on classe will have to be moved in this class.
		- refactor to remove duplication with metaclass,...."

	^ String streamContents: [ :s |
		  forClass superclass
			  ifNotNil: [ s nextPutAll: forClass superclassNameForDefinition ]
			  ifNil: [ s nextPutAll: 'nil' ].

		  self msgAndClassNameOn: s.
		  forClass classLayout isFixedLayout
				ifFalse: [ self layoutOn: s ].

			self class customizers do: [ :customizer | customizer fluidClassDefinitionFor: forClass on: s ].
			self class displayEmptySlots
				ifTrue: [ self slotsOn: s ]
		  		ifFalse: [forClass slots ifNotEmpty: [ self slotsOn: s ]].
		  forClass classVariables ifNotEmpty: [ self sharedVariablesOn: s ].
		  forClass sharedPools ifNotEmpty: [ self sharedPoolsOn: s ].

		  self tagOn: s.
		  self packageOn: s ]
]

{ #category : 'template' }
FluidClassDefinitionPrinter >> classDefinitionTemplateInPackage: aPackageName tag: aTagName named: aClassName [

	^ String streamContents: [ :s |
		  s
			  nextPutAll: 'Object << ';
			  print: aClassName asSymbol;
			  newLine;
			  tab;
			  nextPutAll: 'layout: FixedLayout;';
			  newLine;
			  tab;
			  nextPutAll: 'traits: {};';
			  newLine;
			  tab;
			  nextPutAll: 'slots: {};';
			  newLine;
			  tab;
			  nextPutAll: 'sharedVariables: {};';
			  newLine;
			  tab;
			  nextPutAll: 'sharedPools: {};';
			  newLine;
			  tab;
			  nextPutAll: 'tag: ''';
			  nextPutAll: (aTagName ifNil: [ '' ]);
			  nextPutAll: ''' ;';
			  newLine;
			  tab;
			  nextPutAll: 'package: ''';
			  nextPutAll: aPackageName;
			  nextPutAll: '''' ]
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> classVariableDefinitionsOn: aStream [
	"Answer a string that evaluates to the definition of the class Variables"

		| fullDef |
		forClass classVariables
			ifEmpty: [ aStream nextPutAll: '{}' ]
			ifNotEmpty:[  :clsVars|
		aStream nextPutAll: '{'.
		clsVars do: [:global |
				aStream space.
				aStream nextPutAll: global definitionString.
				fullDef := global needsFullDefinition.
				aStream space.]
			separatedBy: [
				aStream nextPutAll: '.'.
				fullDef ifTrue: [ aStream newLine;tab;tab;tab;tab ]].
		aStream nextPutAll: '}'. ]
]

{ #category : 'template' }
FluidClassDefinitionPrinter >> compactClassDefinitionTemplateInPackage: aPackageName tag: aTagName [

	^ String streamContents: [ :s |
		  s
			  nextPutAll: 'Object << #MyClass';
			  newLine;
			  tab;
			  nextPutAll: 'slots: {};';
			  newLine;
			  tab.
		  aTagName ifNotNil: [
			  s
				  nextPutAll: 'tag: ';
				  print: aTagName;
				  nextPutAll: ';';
				  newLine;
				  tab ].
		  s
			  nextPutAll: 'package: ''';
			  nextPutAll: aPackageName;
			  nextPutAll: '''' ]
]

{ #category : 'expanded double dispatch API' }
FluidClassDefinitionPrinter >> expandedDefinitionString [

	^ String streamContents: [ :s | "in case of ProtoObject"
			  forClass superclass
				  ifNil: [ s nextPutAll: 'nil' ]
				  ifNotNil: [ s nextPutAll: forClass superclassNameForDefinition ].
			  self msgAndClassNameOn: s.
			  self layoutOn: s.

			  self class customizers do: [ :customizer | customizer extendedFluidClassDefinitionFor: forClass on: s ].
			  self slotsOn: s.
			  self sharedVariablesOn: s.
			  self sharedPoolsOn: s.
			  forClass packageTag isRoot
				  ifTrue: [
						  s
							  newLine;
							  tab;
							  nextPutAll: 'tag: '''';' ]
				  ifFalse: [ self tagOn: s ].
			  self packageOn: s ]
]

{ #category : 'expanded double dispatch API' }
FluidClassDefinitionPrinter >> expandedMetaclassDefinitionString [

	^ String streamContents: [ :s |
			  forClass soleInstance = ProtoObject
				  ifTrue: [ "we are on the class of ProtoObject class.
				Yes this is strange but the fluid printer is printing
				this."
					  s nextPutAll: 'Class class << ProtoObject class' ]
				  ifFalse: [
						  s nextPutAll: forClass superclassNameForDefinition.
						  s nextPutAll: ' << '.
						  s nextPutAll: forClass name ].

			  self class customizers do: [ :customizer | customizer extendedFluidClassDefinitionFor: forClass on: s ].
			  s newLine; tab.
			  s nextPutAll: 'slots: '.
			  self slotDefinitionsOn: s ]
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> lastSlotsOn: s [

	s newLine; tab.
	s nextPutAll: 'slots: '.
	self slotDefinitionsOn: s
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> layoutOn: s [
	"Layout is always followed by other message ultimately package: so it terminates with ;"
	s
		newLine;
		tab;
		nextPutAll: 'layout: ';
		nextPutAll: forClass classLayout class name;
		nextPutAll: ';'
]

{ #category : 'definition double dispatch API' }
FluidClassDefinitionPrinter >> metaclassDefinitionString [

	^ String streamContents: [ :strm |
		forClass superclass
			ifNotNil: [ forClass = ProtoObject class
								ifFalse: [
								strm
									nextPutAll: forClass superclassNameForDefinition;
									nextPutAll: ' << ';
									nextPutAll: forClass name ]
								ifTrue: [ strm
									nextPutAll: 'Class class << ';
									nextPutAll: forClass name ] ]
			ifNil: [ strm nextPutAll: 'ProtoObject ' ].
		self class customizers do: [ :customizer | customizer fluidMetaclassDefinitionFor: forClass on: strm ].
		self class displayEmptySlots
				ifTrue: [ self lastSlotsOn: strm ]
		  		ifFalse: [forClass slots ifNotEmpty: [ self lastSlotsOn: strm ]]]
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> msgAndClassNameOn: s [

	s
		nextPutAll: ' << #';
		nextPutAll: forClass name
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> packageOn: s [
	"The code to get the package name is not nice but it is possible we are asking the definition to a class that was uninstalled from the system and in that case it does not know its package anymore. And some code in the image expect to have the package of the class with the same name instead."

	s
		newLine;
		tab;
		nextPutAll: 'package: ';
		nextPut: $';
		nextPutAll: forClass package name;
		nextPut: $'
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> sharedPoolsOn: s [
	"shared pool message is always followed by other message ultimately package: so it terminates with ;"
	s
		newLine;
		tab;
		nextPutAll: 'sharedPools: {'.
	forClass sharedPools
		do: [ :p |
			s space.
			s nextPutAll: p name.
			s space ]
		separatedBy: [ s nextPutAll: '.' ].
	s
		nextPutAll: '};'
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> sharedVariablesOn: s [
	"shared variable is always followed by other message ultimately package: so it terminates with ;"
	s
		newLine;
		tab;
		nextPutAll: 'sharedVariables: '.
	self classVariableDefinitionsOn: s.
	s
		nextPutAll: ';'
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> slotDefinitionString [
	"Answer a string that represents an executable description of my Slots"

	^String streamContents: [ :str | self slotDefinitionsOn: str]
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> slotDefinitionsOn: aStream [
	"If the class has many instance variable print one slot per line, do the same for complex slots."

	| oneSlotPerLine localSlots |
	"We could have the heuristics based on the sum of the slot name character length."
	oneSlotPerLine := false.
	localSlots := forClass localSlots.
	( localSlots size > 8 or: [ localSlots anySatisfy: [ :s | s needsFullDefinition ]])
		ifTrue: [ localSlots size = 1 ifFalse: [ oneSlotPerLine := true ] ].
	aStream nextPutAll: '{'.
	"To start aligned really nice when we have two complex slots"
	oneSlotPerLine ifTrue: [
		self slotShiftOn: aStream ].
	localSlots
		do: [ :slot |
			aStream space.
			aStream nextPutAll: slot definitionString.
			oneSlotPerLine := slot needsFullDefinition | oneSlotPerLine.
			aStream space ]
		separatedBy: [
			aStream nextPutAll: '.'.
			oneSlotPerLine ifTrue: [ self slotShiftOn: aStream ] ].
	aStream nextPutAll: '}'
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> slotShiftOn: aStream [

	aStream
		newLine;
		tab;
		tab;
		tab
]

{ #category : 'elementary operations' }
FluidClassDefinitionPrinter >> slotsOn: s [
	"uses: can the last part of a definition so watch out for terminating ;"

	self lastSlotsOn: s.
	s nextPutAll: ';'
]

{ #category : 'expanded double dispatch API' }
FluidClassDefinitionPrinter >> tagOn: aStream [
	"We don't print if the tag is the root tag."
	forClass packageTag isRoot ifTrue: [ ^ self ].

	aStream
		newLine;
		tab;
		nextPutAll: 'tag: ''';
		nextPutAll: forClass packageTag name asString;
		nextPutAll: ''';'
]

{ #category : 'printing' }
FluidClassDefinitionPrinter >> testClassDefinitionTemplateInPackage: aPackageName tag: aTagName [

	^ String streamContents: [ :s |
		  s
			  nextPutAll: 'TestCase << #MyTest';
			  newLine;
			  tab;
			  nextPutAll: 'slots: {};';
			  newLine;
			  tab;
			  nextPutAll: 'tag: ''';
			  nextPutAll: (aTagName ifNil: [ '' ]);
			  nextPutAll: ''' ;';
			  newLine;
			  tab;
			  nextPutAll: 'package: ''' , aPackageName , '''' ]
]
