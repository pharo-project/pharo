"
I am a method, but not a compiled method storing bytecode, but a high-level model of a method referencing the AST.

to be compatible to CompiledMethod, I forward sends to a compiled method of myself.

When I am installed in a class, #run:with:in: will compile a new compiledMethod and install it. This compiledMethod has a reference to me. We form a ""twin"" were we reference each other and either can be installed.

call #invalidate to force the installation of the ReflectiveMethod, and therefore code generation on the next execution.
"
Class {
	#name : 'ReflectiveMethod',
	#superclass : 'Object',
	#type : 'variable',
	#instVars : [
		'ast',
		'compiledMethod'
	],
	#category : 'Reflectivity-Core',
	#package : 'Reflectivity',
	#tag : 'Core'
}

{ #category : 'instance creation' }
ReflectiveMethod class >> on: aCompiledMethod [
	^self new
		compiledMethod: aCompiledMethod
]

{ #category : 'accessing' }
ReflectiveMethod >> ast [
	^ast
]

{ #category : 'evaluation' }
ReflectiveMethod >> buildWrapperMethodNodeFor: originalAST calling: wrappedMethod [

	| send assignmentNode wrapperMethod |
	send := OCMessageNode
		        receiver: OCVariableNode selfNode
		        selector: (OCSelectorNode value: #rFwithArgs:executeMethod:)
		        arguments: {
				        (OCArrayNode statements: originalAST arguments).
				        (OCLiteralNode value: wrappedMethod) }.
	assignmentNode := OCAssignmentNode
		                  variable: (OCVariableNode named: #RFReifyValueVar)
		                  value: send.
	wrapperMethod := OCMethodNode
		                 selector: originalAST selector
		                 arguments: originalAST arguments
		                 body: assignmentNode asSequenceNode.
	wrapperMethod methodClass: originalAST methodClass.
	wrapperMethod propertyAt: #wrapperMethod put: true.
	^ wrapperMethod
]

{ #category : 'evaluation' }
ReflectiveMethod >> compileAST [

	| method |
	compiledMethod saveBcToASTCacheWithAST: ast.
	OCASTSemanticCleaner clean: ast.
	ast compilationContext
		semanticAnalyzerClass: RFSemanticAnalyzer;
		astTranslatorClass: RFASTTranslator.
	ast doSemanticAnalysis. "force semantic analysis"
	method := ast generateMethod.
	"#generateMethod sets the generated method as a property, put back the old"
	ast compiledMethod: compiledMethod.
	method sourcePointer: compiledMethod sourcePointer.
	^ method
]

{ #category : 'evaluation' }
ReflectiveMethod >> compileAndInstallCompiledMethod [
	self unwrapWrapperAST.
	self wrapperNeeded ifTrue: [ self generatePrimitiveWrapper ].
	self recompileAST.
	self installCompiledMethod
]

{ #category : 'accessing' }
ReflectiveMethod >> compiledMethod [
	^compiledMethod
]

{ #category : 'accessing' }
ReflectiveMethod >> compiledMethod: aCompiledMethod [

	compiledMethod := aCompiledMethod.
	ast := compiledMethod ast
]

{ #category : 'invalidate' }
ReflectiveMethod >> createTwin [
	"do nothing"
]

{ #category : 'invalidate' }
ReflectiveMethod >> decreaseLinkCount [
	self ast decreaseLinkCount
]

{ #category : 'invalidate' }
ReflectiveMethod >> destroyTwin [
	| previousOriginalMethod |
	previousOriginalMethod := ast
		propertyAt: #wrappedOriginalMethod
		ifAbsent: [ nil ].
	self unwrapWrapperAST.
	ast removeProperty: #linkCount ifAbsent: [ "nothing to do" ].
	self recompileAST.
	self installCompiledMethod.
	previousOriginalMethod ifNotNil: [ previousOriginalMethod reflectiveMethod: nil ].
	compiledMethod reflectiveMethod: nil.
	self class codeSupportAnnouncer unsubscribe: self.
	self class codeChangeAnnouncer unsubscribe: self
]

{ #category : 'reflective operations' }
ReflectiveMethod >> doesNotUnderstand: aMessage [
	^aMessage sendTo: compiledMethod
]

{ #category : 'forwarding' }
ReflectiveMethod >> flushCache [
	"See MethodDictionary class comment."
	<primitive: 116>
]

{ #category : 'evaluation' }
ReflectiveMethod >> generatePrimitiveWrapper [

	| originalAST originalMethod methodLinks wrappedMethod wrapperMethod |
	originalAST := ast.
	originalMethod := compiledMethod.
	methodLinks := originalAST removeProperty: #links ifAbsent: [ nil ].
	[ wrappedMethod := self compileAST ] ensure: [
		methodLinks ifNotNil: [ originalAST propertyAt: #links put: methodLinks ] ].
	wrapperMethod := self
		                 buildWrapperMethodNodeFor: originalAST
		                 calling: wrappedMethod.
	wrapperMethod propertyAt: #wrappedAST put: originalAST.
	wrapperMethod propertyAt: #wrappedOriginalMethod put: originalMethod.
	originalAST
		propertyAt: #linkCount
		ifPresent: [ :count | wrapperMethod linkCount: count ].
	methodLinks ifNotNil: [
		wrapperMethod propertyAt: #links put: methodLinks ].
	ast := wrapperMethod
]

{ #category : 'testing' }
ReflectiveMethod >> hasMetaLinks [
	^self linkCount > 0
]

{ #category : 'testing' }
ReflectiveMethod >> hasRealPrimitiveMethod [

	compiledMethod isRealPrimitive ifTrue: [ ^ true ].
	^ (ast propertyAt: #wrappedOriginalMethod ifAbsent: [ nil ])
		ifNil: [ false ]
		ifNotNil: [ :originalMethod | originalMethod isRealPrimitive ]
]

{ #category : 'invalidate' }
ReflectiveMethod >> increaseLinkCount [
	self ast increaseLinkCount
]

{ #category : 'invalidate' }
ReflectiveMethod >> installCompiledMethod [
	self installMethod: compiledMethod.
	OCASTCache default at: compiledMethod put: ast
]

{ #category : 'invalidate' }
ReflectiveMethod >> installLink: aMetaLink [
	self increaseLinkCount.
	(self ast hasOption: #optionCompileOnLinkInstallation for: aMetaLink)
		ifTrue: [ self compileAndInstallCompiledMethod ]
]

{ #category : 'invalidate' }
ReflectiveMethod >> installMethod: aMethod [
	"add to method dictionary"
	ast methodClass methodDict at: aMethod selector put: aMethod
]

{ #category : 'invalidate' }
ReflectiveMethod >> installReflectiveMethod [
	self installMethod: self
]

{ #category : 'invalidate' }
ReflectiveMethod >> invalidate [
	"nop: I am already installed"
]

{ #category : 'forwarding' }
ReflectiveMethod >> isFromTrait [
	^ compiledMethod isFromTrait
]

{ #category : 'accessing' }
ReflectiveMethod >> linkCount [
	^self ast linkCount
]

{ #category : 'accessing' }
ReflectiveMethod >> linkCount: aNumber [
	self ast linkCount: aNumber
]

{ #category : 'invalidate' }
ReflectiveMethod >> metaLinkOptions [
	^{
	#invalidate -> #( + optionCompileOnLinkInstallation).
	#increaseLinkCount -> #( + optionCompileOnLinkInstallation).
	#linkCount: -> #( + optionCompileOnLinkInstallation).
	#methodClass: -> #( + optionCompileOnLinkInstallation).
	#compiledMethod: -> #( + optionCompileOnLinkInstallation).
	#ast -> #( + optionCompileOnLinkInstallation).
	#installCompiledMethod -> #( + optionCompileOnLinkInstallation).
	#installReflectiveMethod -> #( + optionCompileOnLinkInstallation).
	#installMethod:-> #( + optionCompileOnLinkInstallation).
	#installLink: -> #( + optionCompileOnLinkInstallation).
	#removeLink: -> #( + optionCompileOnLinkInstallation).
	#selector: -> #( + optionCompileOnLinkInstallation).
	#run:with:in: -> #( + optionCompileOnLinkInstallation).
	#compiledMethod -> #( + optionCompileOnLinkInstallation).
	#reflectiveMethod -> #( + optionCompileOnLinkInstallation).
	#decreaseLinkCount -> #( + optionCompileOnLinkInstallation).
	#metaLinkOptions -> #( + optionCompileOnLinkInstallation)
	}
]

{ #category : 'forwarding' }
ReflectiveMethod >> methodClass: aClass [
	^compiledMethod methodClass: aClass
]

{ #category : 'removing' }
ReflectiveMethod >> package [

	^ self extensionPackage ifNil: [ self origin package ]
]

{ #category : 'printing' }
ReflectiveMethod >> printOn: aStream [
	"Overrides method inherited from the byte arrayed collection."

	aStream
		print: ast methodClass;
		nextPutAll: '>>';
		store: self selector;
		nextPutAll: ' (ReflectiveMethod)'
]

{ #category : 'evaluation' }
ReflectiveMethod >> recompileAST [

	compiledMethod := self compileAST.
	"This is bad.
	Reflectivity has its own method installation process
	This makes us duplicate behavior in here to pass the properties of old methods to ones"
	ast compiledMethod migratePersistingPropertiesIn: compiledMethod.
	ast compiledMethod: compiledMethod.
	compiledMethod reflectiveMethod: self
]

{ #category : 'accessing' }
ReflectiveMethod >> reflectiveMethod [
	^self
]

{ #category : 'removing' }
ReflectiveMethod >> removeFromPackage [

	self isFromTrait ifFalse: [ self package ifNotNil: [ :package | package removeMethod: self ] ]
]

{ #category : 'invalidate' }
ReflectiveMethod >> removeLink: aMetaLink [
	self decreaseLinkCount.
	self linkCount = 0 ifTrue: [ ^ self destroyTwin ].
	(aMetaLink optionCompileOnLinkInstallation or: [ self hasRealPrimitiveMethod ])
		ifTrue: [ self compileAndInstallCompiledMethod ]
		ifFalse: [ compiledMethod invalidate ]
]

{ #category : 'evaluation' }
ReflectiveMethod >> run: aSelector with: anArray in: aReceiver [
	"we install the old one as the compiler might need it"
	self installCompiledMethod.
	self compileAndInstallCompiledMethod.
	^aReceiver rFwithArgs: anArray executeMethod: compiledMethod
]

{ #category : 'forwarding' }
ReflectiveMethod >> selector [
	^compiledMethod selector
]

{ #category : 'forwarding' }
ReflectiveMethod >> selector: aSymbol [
	^compiledMethod selector: aSymbol
]

{ #category : 'spotter' }
ReflectiveMethod >> spotterActDefault [
	^ self compiledMethod spotterActDefault
]

{ #category : 'spotter' }
ReflectiveMethod >> spotterItemsFor: aStep [
	"do nothing for compiled method"
]

{ #category : 'spotter' }
ReflectiveMethod >> spotterPreviewIn: aComposite [
	<spotterPreview: 10>
	self compiledMethod spotterPreviewIn: aComposite
]

{ #category : 'spotter' }
ReflectiveMethod >> spotterSelectFor: aStep [
	self compiledMethod spotterSelectFor: aStep
]

{ #category : 'evaluation' }
ReflectiveMethod >> syncWrapperLinksFrom: wrapperAST to: originalAST [

	| origLinks wrapperLinks mergedLinks |
	origLinks := originalAST propertyAt: #links ifAbsent: [ #() ].
	wrapperLinks := wrapperAST propertyAt: #links ifAbsent: [ #() ].
	mergedLinks := OrderedCollection withAll: origLinks.
	wrapperLinks
		reject: [ :each | mergedLinks includes: each ]
		thenDo: [ :each | mergedLinks add: each ].
	wrapperLinks do: [ :each |
		(each nodes includes: wrapperAST) ifTrue: [
			each removeNode: wrapperAST.
			each installOn: originalAST ] ].
	mergedLinks
		ifEmpty: [ originalAST removeProperty: #links ifAbsent: [ ] ]
		ifNotEmpty: [ originalAST propertyAt: #links put: mergedLinks ]
]

{ #category : 'evaluation' }
ReflectiveMethod >> unwrapWrapperAST [

	| wrapperAST originalAST |
	(ast hasProperty: #wrapperMethod) ifFalse: [ ^ self ].
	wrapperAST := ast.
	originalAST := wrapperAST
		propertyAt: #wrappedAST
		ifAbsent: [ [ compiledMethod parseTree ] on: Error do: [ compiledMethod decompile ] ].
	self syncWrapperLinksFrom: wrapperAST to: originalAST.
	wrapperAST
		propertyAt: #linkCount
		ifPresent: [ :count | originalAST linkCount: count ].
	compiledMethod := wrapperAST
		propertyAt: #wrappedOriginalMethod
		ifAbsent: [ originalAST compiledMethod ifNil: [ compiledMethod ] ].
	originalAST compiledMethod: compiledMethod.
	ast := originalAST
]

{ #category : 'evaluation' }
ReflectiveMethod >> wrapperNeeded [
	(ast hasProperty: #wrapperMethod) ifTrue: [ ^false ].
	ast hasMetalink ifFalse: [ ^false ].
	compiledMethod isRealPrimitive ifTrue: [ ^true ].
	ast hasMetalinkAfter ifTrue: [ ^true ].
	^false
]
