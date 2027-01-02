Class {
	#name : 'MetaLinkObjectAPITest',
	#superclass : 'ReflectivityTestCase',
	#instVars : [
		'tag'
	],
	#category : 'Reflectivity-Tests-Base',
	#package : 'Reflectivity-Tests',
	#tag : 'Base'
}

{ #category : 'asserting' }
MetaLinkObjectAPITest >> assertLinkToInstVarOf: aTrait option: option isOn: nodes [

	| link |
	link := self link.
	aTrait link: link toSlotNamed: #instVar option: option.
	self assertCollection: link nodes hasSameElements: nodes.
	nodes do: [ :node | self assert: node hasMetaLinks ].

	link uninstall.
	self assertEmpty: link nodes.
	nodes do: [ :node | self deny: node hasMetaLinks ]
]

{ #category : 'initialization' }
MetaLinkObjectAPITest >> link [
	^ MetaLink new
		metaObject: self;
		selector: #tagExec:;
		arguments: #(object);
		control: #after
]

{ #category : 'initialization' }
MetaLinkObjectAPITest >> linkForTemp [
	| okNode |
	okNode := OCLiteralValueNode value: 'ok'.
	^ MetaLink new
		metaObject: self;
		selector: #tagExec:;
		arguments: (Array with: okNode);
		control: #after
]

{ #category : 'running' }
MetaLinkObjectAPITest >> setUp [
	super setUp.
	tag := OrderedCollection new.
	MetaLink uninstallAll
]

{ #category : 'tagging' }
MetaLinkObjectAPITest >> tagExec: aTag [
	tag add: aTag
]

{ #category : 'class api' }
MetaLinkObjectAPITest >> testLinkClassToAST [
	| link instance |
	link := self link.

	ReflectivityExamples2 link: link toAST: (ReflectivityExamples2 >> #exampleMethod) ast.
	self assert: tag isEmpty.
	instance := ReflectivityExamples2 new.
	instance exampleMethod.
	self assert: tag size equals: 1.
	self assert: tag first identicalTo: instance.
	
	link uninstall
]

{ #category : 'class api' }
MetaLinkObjectAPITest >> testLinkClassToClassVarNamed [
	| link instance |
	link := self link.

	ReflectivityExamples2 link: link toClassVariableNamed: #classVar.
	self assert: tag isEmpty.

	instance := ReflectivityExamples2 new.
	instance methodWithClassVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	link uninstall
]

{ #category : 'class api' }
MetaLinkObjectAPITest >> testLinkClassToSlotNamed [
	| link instance |
	link := self link.

	ReflectivityExamples2 link: link toSlotNamed: #instVar.
	self assert: tag isEmpty.

	instance := ReflectivityExamples2 new.
	instance methodWithInstVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	link uninstall
]

{ #category : 'class api' }
MetaLinkObjectAPITest >> testLinkClassToSlotNamedUninstall [
	| link instance |
	link := self link.

	ReflectivityExamples2 link: link toSlotNamed: #instVar.
	self assert: tag isEmpty.
	instance := ReflectivityExamples2 new.
	instance methodWithInstVarAccess.
	self assert: tag size equals: 2.

	link uninstall.
	instance methodWithInstVarAccess.
	self assert: tag size equals: 2
]

{ #category : 'class api' }
MetaLinkObjectAPITest >> testLinkClassToTempVarNamed [
	| link instance |
	link := self linkForTemp.

	ReflectivityExamples2 link: link toTemporaryNamed: #temp inMethod: #methodWithTempVarAccess.
	self assert: tag isEmpty.

	instance := ReflectivityExamples2 new.
	instance methodWithTempVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t = 'ok' ]).

	link uninstall
]

{ #category : 'object - api' }
MetaLinkObjectAPITest >> testLinkObjectToAST [
	| link instance instance2 |
	link := self link.

	instance := ReflectivityExamples2 new.
	instance2 := ReflectivityExamples2 new.

	instance link: link toAST: (ReflectivityExamples2 >> #exampleMethod) ast.
	self assert: tag isEmpty.

	instance exampleMethod.
	instance2 exampleMethod.
	self assert: tag size equals: 1.
	self assert: tag first identicalTo: instance
]

{ #category : 'object - api' }
MetaLinkObjectAPITest >> testLinkObjectToClassVarName [
	| link instance |
	link := self link.

	instance := ReflectivityExamples2 new.

	instance link: link toClassVariableNamed: #classVar.
	self assert: tag isEmpty.

	instance methodWithClassVarAccess.
	ReflectivityExamples2 new methodWithClassVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'object - api' }
MetaLinkObjectAPITest >> testLinkObjectToSlotNamed [
	| link instance |
	link := self link.

	instance := ReflectivityExamples2 new.

	instance link: link toSlotNamed: #instVar.
	self assert: tag isEmpty.

	instance methodWithInstVarAccess.
	ReflectivityExamples2 new methodWithInstVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'object - api' }
MetaLinkObjectAPITest >> testLinkObjectToTempVarName [
	| link instance |
	link := self link.

	instance := ReflectivityExamples2 new.

	instance link: link toTemporaryNamed: #temp inMethod: #methodWithTempVarAccess.
	self assert: tag isEmpty.

	instance methodWithTempVarAccess.
	ReflectivityExamples2 new methodWithTempVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'object - api' }
MetaLinkObjectAPITest >> testLinkObjectsOfSiblingClassesToSlotNamed [
	"The variable that two classes inherit is the same object in both. The link still goes on an object of each."

	| link instances |
	link := self link.
	[
		instances := #( #DummySiblingClass1 #DummySiblingClass2 ) collect: [ :name |
			             (ReflectivityExamples2 << name package: 'DummyPackage') install new ].
		instances do: [ :instance | instance link: link toSlotNamed: #instVar option: #write ].

		instances do: [ :instance | instance methodWithInstVarAccess ].
		self assert: (tag occurrencesOf: instances first) equals: 2.
		self assert: (tag occurrencesOf: instances second) equals: 2 ] ensure: [
			link uninstall.
			self packageOrganizer removePackage: 'DummyPackage' ]
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToClassVarNameAll [
	| link instance |
	link := self link.

	"For all instances"
	instance := ReflectivityExamples2 new.
	ReflectivityExamples2 link: link toClassVariableNamed: #classVar option: #all.
	self assert: tag isEmpty.

	instance methodWithClassVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance link: link toClassVariableNamed: #classVar option: #all.

	instance methodWithClassVarAccess.
	ReflectivityExamples2 new methodWithClassVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToClassVarNameReads [
	| link instance |
	link := self link.

	"For all instances"
	instance := ReflectivityExamples2 new.
	ReflectivityExamples2 link: link toClassVariableNamed: #classVar option: #read.
	self assert: tag isEmpty.

	instance methodWithClassVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance link: link toClassVariableNamed: #classVar option: #read.

	instance methodWithClassVarAccess.
	ReflectivityExamples2 new methodWithClassVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToClassVarNameWrites [
	| link instance |
	link := self link.

	"For all instances"
	instance := ReflectivityExamples2 new.
	ReflectivityExamples2 link: link toClassVariableNamed: #classVar option: #write.
	self assert: tag isEmpty.

	instance methodWithClassVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance link: link toClassVariableNamed: #classVar option: #write.

	instance methodWithClassVarAccess.
	ReflectivityExamples2 new methodWithClassVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToSlotNamedAll [
	| link instance |
	link := self link.
	instance := ReflectivityExamples2 new.

	"For all instances"
	ReflectivityExamples2 link: link toSlotNamed: #instVar option: #all.
	self assert: tag isEmpty.

	instance methodWithInstVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance link: link toSlotNamed: #instVar option: #all.

	instance methodWithInstVarAccess.
	ReflectivityExamples2 new methodWithInstVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToSlotNamedReads [
	| link instance |
	link := self link.
	instance := ReflectivityExamples2 new.

	"For all instances"
	ReflectivityExamples2 link: link toSlotNamed: #instVar option: #read.
	self assert: tag isEmpty.

	instance methodWithInstVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance link: link toSlotNamed: #instVar option: #read.

	instance methodWithInstVarAccess.
	ReflectivityExamples2 new methodWithInstVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToSlotNamedWrites [
	| link instance |
	link := self link.
	instance := ReflectivityExamples2 new.

	"For all instances"
	ReflectivityExamples2 link: link toSlotNamed: #instVar option: #write.
	self assert: tag isEmpty.

	instance methodWithInstVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance link: link toSlotNamed: #instVar option: #write.

	instance methodWithInstVarAccess.
	ReflectivityExamples2 new methodWithInstVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToTempVarNameAll [
	| link instance |
	link := self link.
	instance := ReflectivityExamples2 new.

	"For all instances"
	ReflectivityExamples2
		link: link
		toTemporaryNamed: #temp
		inMethod: #methodWithTempVarAccess
		option: #all.
	self assert: tag isEmpty.

	instance methodWithTempVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance
		link: link
		toTemporaryNamed: #temp
		inMethod: #methodWithTempVarAccess
		option: #all.

	instance methodWithTempVarAccess.
	ReflectivityExamples2 new methodWithTempVarAccess.

	self assert: tag size equals: 4.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToTempVarNameReads [
	| link instance |
	link := self link.
	instance := ReflectivityExamples2 new.

	"For all instances"
	ReflectivityExamples2
		link: link
		toTemporaryNamed: #temp
		inMethod: #methodWithTempVarAccess
		option: #read.
	self assert: tag isEmpty.

	instance methodWithTempVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance
		link: link
		toTemporaryNamed: #temp
		inMethod: #methodWithTempVarAccess
		option: #read.

	instance methodWithTempVarAccess.
	ReflectivityExamples2 new methodWithTempVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'common api' }
MetaLinkObjectAPITest >> testLinkToTempVarNameWrites [
	| link instance |
	link := self link.
	instance := ReflectivityExamples2 new.

	"For all instances"
	ReflectivityExamples2
		link: link
		toTemporaryNamed: #temp
		inMethod: #methodWithTempVarAccess
		option: #write.
	self assert: tag isEmpty.

	instance methodWithTempVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ]).

	"For instance only"
	link uninstall.
	tag := OrderedCollection new.
	instance
		link: link
		toTemporaryNamed: #temp
		inMethod: #methodWithTempVarAccess
		option: #write.

	instance methodWithTempVarAccess.
	ReflectivityExamples2 new methodWithTempVarAccess.

	self assert: tag size equals: 2.
	self assert: (tag allSatisfy: [ :t | t == instance ])
]

{ #category : 'class api' }
MetaLinkObjectAPITest >> testLinkTraitToSlotNamed [

	{
		TReflectivityExamples.
		TReflectivityExamples class } do: [ :trait |
			| read write |
			read := (trait >> #instVar) ast statements first value.
			write := (trait >> #instVar:) ast statements first.
			self assertLinkToInstVarOf: trait option: #read isOn: { read }.
			self assertLinkToInstVarOf: trait option: #write isOn: { write }.
			self assertLinkToInstVarOf: trait option: #all isOn: {
				read.
				write } ]
]

{ #category : 'class api' }
MetaLinkObjectAPITest >> testLinkTraitToSlotNamedTwice [

	| link |
	link := self link.
	2 timesRepeat: [ TReflectivityExamples link: link toSlotNamed: #instVar option: #read ].
	self assert: (TReflectivityExamples >> #instVar) ast statements first value links size equals: 1.
	link uninstall
]
