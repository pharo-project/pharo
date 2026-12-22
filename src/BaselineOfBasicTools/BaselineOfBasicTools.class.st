"
This baseline is used to generate Pharo images from the local clone of pharo-project/pharo repository. 

Depends on:
- BaselineOfUI

Load type: 
- atomic

Installs:
- SUnit UI
- Nautilus
- NECompletion
- ProcessBrowsers
- profillers
- different Metacello repositories
- Monticello GUI
- ProfStef
- Athens
..and some other packages
"
Class {
	#name : 'BaselineOfBasicTools',
	#superclass : 'BaselineOf',
	#classVars : [
		'Initialized'
	],
	#category : 'BaselineOfBasicTools',
	#package : 'BaselineOfBasicTools'
}

{ #category : 'baselines' }
BaselineOfBasicTools >> baseline: spec [

	<baseline>
	| repository |
	repository := self packageRepositoryURLForSpec: spec.
	spec for: #common do: [
			spec postLoadDoIt: #postload:package:.

			spec
				baseline: 'Traits' with: [ spec loads: 'core-traits' from: repository ];
				baseline: 'SUnit' with: [ spec loads: 'Core' from: repository ];
				baseline: 'Debugging' with: [ spec loads: 'Core' from: repository ];
				baseline: 'UnifiedFFI' with: [ spec repository: repository ];
				baseline: 'ThreadedFFI' with: [ spec repository: repository ];
				baseline: 'UIInfrastructure' with: [ spec repository: repository ];
				baseline: 'UI' with: [ spec repository: repository ];
				baseline: 'Reflectivity' with: [ spec repository: repository ];
				baseline: 'DebugPoints' with: [ spec repository: repository ];
				baseline: 'DebuggerCLI' with: [ spec loads: #('Core' 'Tests') from: repository ];
				baseline: 'Athens' with: [
						spec
							loads: 'Cairo-core';
							repository: repository ].
			spec package: 'Tool-ExternalBrowser'.
			spec baseline: 'EnlumineurFormatter' with: [
					spec
						loads: 'Core';
						repository: repository ].
			spec package: 'System-Changes'.
			spec package: 'Tool-Profilers'.
			spec package: 'NECompletion'.
			spec package: 'NECompletion-Morphic'.
			spec package: 'NECompletion-Preferences'.
			spec package: 'CodeExport'.
			spec package: 'System-Sources-Tests'. "<= Not sure this one should be here but it is where the classes were loaded before been extracted from Tests package."

			spec package: 'ClassDefinitionPrinters-Tests'.
			spec package: 'Network-Mail'.
			spec package: 'Network-Mail-Tests'.
			spec baseline: 'Refactoring' with: [
					spec
						repository: repository;
						loads: #( 'Core' 'Refactoring-CompilerSupport' 'Refactoring-CompilerSupport-Tests' ) ].
					
			spec baseline: 'RefactoringUI' with: [
					spec
						repository: repository;
						loads: #( 'Core' 'Tests' ) ].		

			spec package: 'Monticello-BackwardCompatibility'.
			spec package: 'MonticelloFileServices'.

			self specRefactoring: spec.

			spec package: 'Tools-CodeNavigation'.
			spec package: 'Tool-Diff'.
			spec package: 'Tool-ImageCleaner'.
			spec package: 'Tools' ]
]

{ #category : 'actions' }
BaselineOfBasicTools >> postload: loader package: packageSpec [
	"Ignore pre and post loads if already executed"

	Initialized = true ifTrue: [ ^ self ].
	
  	OCParser deprecatedAliases: { #RBParser } in: #Pharo14.
	OCScanner deprecatedAliases: { #RBScanner } in: #Pharo14.
	OCPatternScanner deprecatedAliases: { #RBPatternScanner } in: #Pharo14.
	OCPatternParser deprecatedAliases: { #RBPatternParser } in: #Pharo14.
	
	
	OCNode deprecatedAliases: { #RBNode. #ASTNode } in: #Pharo13.
	OCProgramNode deprecatedAliases: { #RBProgramNode. #ASTProgramNode } in: #Pharo13.
	OCValueNode deprecatedAliases: { #RBValueNode. #ASTValueNode } in: #Pharo13.
	OCLiteralNode deprecatedAliases: { #RBLiteralNode. #ASTLiteralNode } in: #Pharo13.
	OCLiteralArrayNode deprecatedAliases: { #RBLiteralArrayNode. #ASTLiteralArrayNode } in: #Pharo13.
	OCLiteralValueNode deprecatedAliases: { #RBLiteralValueNode. #ASTLiteralValueNode } in: #Pharo13.
	OCArrayNode deprecatedAliases: { #RBArrayNode. #ASTArrayNode } in: #Pharo13.
	OCAssignmentNode deprecatedAliases: { #RBAssignmentNode. #ASTAssignmentNode } in: #Pharo13.
	OCCascadeNode deprecatedAliases: { #RBCascadeNode. #ASTCascadeNode } in: #Pharo13.
	OCReturnNode deprecatedAliases: { #RBReturnNode. #ASTReturnNode } in: #Pharo13.
	OCVariableNode deprecatedAliases: { #RBVariableNode. #ASTVariableNode } in: #Pharo13.
	OCCommentNode deprecatedAliases: { #RBComment. #ASTComment } in: #Pharo13.
	OCBlockNode deprecatedAliases: { #RBBlockNode. #ASTBlockNode } in: #Pharo13.
	OCMessageNode deprecatedAliases: { #RBMessageNode. #ASTMessageNode } in: #Pharo13.
	OCSelectorNode deprecatedAliases: { #RBSelectorNode. #ASTSelectorNode } in: #Pharo13.
	OCPragmaNode deprecatedAliases: { #RBPragmaNode. #ASTPragmaNode } in: #Pharo13.
	OCSequenceNode deprecatedAliases: { #RBSequenceNode. #ASTSequenceNode } in: #Pharo13.
	OCAnnotationMarkNode deprecatedAliases: { #RBAnnotationMarkNode. #ASTAnnotationMarkNode } in: #Pharo13.
	OCMethodNode deprecatedAliases: { #RBMethodNode. #ASTMethodNode } in: #Pharo13.
	OCDoItMethodNode deprecatedAliases: { #RBDoItMethodNode. #ASTDoItMethodNode } in: #Pharo13.
	OCEnglobingErrorNode deprecatedAliases: { #RBEnglobingErrorNode. #ASTEnglobingErrorNode } in: #Pharo13.
	OCArrayErrorNode deprecatedAliases: { #RBArrayErrorNode. #ASTArrayErrorNode } in: #Pharo13.
	OCUnfinishedStatementErrorNode deprecatedAliases: { #RBUnfinishedStatementErrorNode. #ASTUnfinishedStatementErrorNode } in: #Pharo13.
	OCLiteralByteArrayErrorNode deprecatedAliases: { #RBLiteralByteArrayErrorNode. #ASTLiteralByteArrayErrorNode } in: #Pharo13.
	OCPragmaErrorNode deprecatedAliases: { #RBPragmaErrorNode. #ASTPragmaErrorNode } in: #Pharo13.
	OCLiteralArrayErrorNode deprecatedAliases: { #RBLiteralArrayErrorNode. #ASTLiteralArrayErrorNode } in: #Pharo13.
	OCParenthesesErrorNode deprecatedAliases: { #RBParenthesesErrorNode. #ASTParenthesesErrorNode } in: #Pharo13.
	OCAssignmentErrorNode deprecatedAliases: { #RBAssignmentErrorNode. #ASTAssignmentErrorNode } in: #Pharo13.
	OCBlockErrorNode deprecatedAliases: { #RBBlockErrorNode. #ASTBlockErrorNode } in: #Pharo13.
	OCTemporariesErrorNode deprecatedAliases: { #RBTemporariesErrorNode. #ASTTemporariesErrorNode } in: #Pharo13.
	OCInvalidCascadeErrorNode deprecatedAliases: { #RBInvalidCascadeErrorNode. #ASTInvalidCascadeErrorNode } in: #Pharo13.
	OCParseErrorNode deprecatedAliases: { #RBParseErrorNode. #ASTParseErrorNode } in: #Pharo13.

	OCAbstractFormatter deprecatedAliases: { #RBAbstractFormatter. #ASTAbstractFormatter } in: #Pharo13.
	OCSimpleFormatter deprecatedAliases: { #RBSimpleFormatter. #ASTSimpleFormatter } in: #Pharo13.

	OCParseTreeSearcher deprecatedAliases: { #RBParseTreeSearcher. #ASTParseTreeSearcher } in: #Pharo13.
	OCParseTreeRule deprecatedAliases: { #RBParseTreeRule. #ASTParseTreeRule } in: #Pharo13.
	OCReplaceRule deprecatedAliases: { #RBReplaceRule. #ASTReplaceRule } in: #Pharo13.
	OCSearchRule deprecatedAliases: { #RBSearchRule. #ASTSearchRule } in: #Pharo13.
	OCBlockReplaceRule deprecatedAliases: { #RBBlockReplaceRule. #ASTBlockReplaceRule } in: #Pharo13.
	OCParseTreeRewriter deprecatedAliases: { #RBParseTreeRewriter. #ASTParseTreeRewriter } in: #Pharo13.
	OCStringReplacement deprecatedAliases: { #RBStringReplacement. #ASTStringReplacement } in: #Pharo13.
	OCStringReplaceRule deprecatedAliases: { #RBStringReplaceRule. #ASTStringReplaceRule } in: #Pharo13.

	OCReadBeforeWrittenTester deprecatedAliases: { #RBReadBeforeWrittenTester. #ASTReadBeforeWrittenTester } in: #Pharo13.
	OCProgramNodeVisitor deprecatedAliases: { #RBProgramNodeVisitor. #ASTProgramNodeVisitor } in: #Pharo13.
	OCReturnNodeAdderVisitor deprecatedAliases: { #RBReturnNodeAdderVisitor. #ASTReturnNodeAdderVisitor } in: #Pharo13.
	OCParseErrorNodeVisitor deprecatedAliases: { #RBParseErrorNodeVisitor. #ASTParseErrorNodeVisitor } in: #Pharo13.
	OCCommentNodeVisitor deprecatedAliases: { #RBCommentNodeVisitor. #ASTCommentNodeVisitor } in: #Pharo13.
	OCGenericNodeVisitor deprecatedAliases: { #RBGenericNodeVisitor. #ASTGenericNodeVisitor } in: #Pharo13.
	OCDumpVisitor deprecatedAliases: { #RBDumpVisitor. #ASTDumpVisitor } in: #Pharo13.
	OCAbstractBlockVisitor deprecatedAliases: { #RBAbstractBlockVisitor. #ASTAbstractBlockVisitor } in: #Pharo13.

	OCErrorNotice deprecatedAliases: { #RBErrorNotice. #ASTErrorNotice } in: #Pharo13.
	OCWarningNotice deprecatedAliases: { #RBWarningNotice. #ASTWarningNotice } in: #Pharo13.
	OCSyntaxErrorNotice deprecatedAliases: { #RBSyntaxErrorNotice. #ASTSyntaxErrorNotice } in: #Pharo13.
	OCNotice deprecatedAliases: { #RBNotice. #ASTNotice } in: #Pharo13.

	OCCommentToken deprecatedAliases: { #RBCommentToken. #ASTCommentToken } in: #Pharo13.
	OCLiteralToken deprecatedAliases: { #RBLiteralToken. #ASTLiteralToken } in: #Pharo13.
	OCSpecialCharacterToken deprecatedAliases: { #RBSpecialCharacterToken. #ASTSpecialCharacterToken } in: #Pharo13.
	OCIdentifierToken deprecatedAliases: { #RBIdentifierToken. #ASTIdentifierToken } in: #Pharo13.
	OCNumberLiteralToken deprecatedAliases: { #RBNumberLiteralToken. #ASTNumberLiteralToken } in: #Pharo13.
	OCToken deprecatedAliases: { #RBToken. #ASTToken } in: #Pharo13.
	OCBinarySelectorToken deprecatedAliases: { #RBBinarySelectorToken. #ASTBinarySelectorToken } in: #Pharo13.
	OCKeywordToken deprecatedAliases: { #RBKeywordToken. #ASTKeywordToken } in: #Pharo13.
	OCAssignmentToken deprecatedAliases: { #RBAssignmentToken. #ASTAssignmentToken } in: #Pharo13.
	OCErrorToken deprecatedAliases: { #RBErrorToken. #ASTErrorToken } in: #Pharo13.
	OCValueToken deprecatedAliases: { #RBValueToken. #ASTValueToken } in: #Pharo13.
	OCEOFToken deprecatedAliases: { #RBEOFToken. #ASTEOFToken } in: #Pharo13.
	OCLiteralArrayToken deprecatedAliases: { #RBLiteralArrayToken. #ASTLiteralArrayToken } in: #Pharo13.
	OCPatternBlockToken deprecatedAliases: { #RBPatternBlockToken. #ASTPatternBlockToken } in: #Pharo13.

	OCPatternMessageNode deprecatedAliases: { #RBPatternMessageNode. #ASTPatternMessageNode } in: #Pharo13.
	OCPatternBlockNode deprecatedAliases: { #RBPatternBlockNode. #ASTPatternBlockNode } in: #Pharo13.
	OCPatternWrapperBlockNode deprecatedAliases: { #RBPatternWrapperBlockNode. #ASTPatternWrapperBlockNode } in: #Pharo13.
	OCPatternMethodNode deprecatedAliases: { #RBPatternMethodNode. #ASTPatternMethodNode } in: #Pharo13.
	OCPatternVariableNode deprecatedAliases: { #RBPatternVariableNode. #ASTPatternVariableNode } in: #Pharo13.
	OCPatternPragmaNode deprecatedAliases: { #RBPatternPragmaNode. #ASTPatternPragmaNode } in: #Pharo13.

	OCDoItVariable deprecatedAliases: { #DoItVariable } in: #Pharo13. "IR"

	OCIRBuilder deprecatedAliases: { #IRBuilder } in: #Pharo13. "
	OCIRInstruction 
  withAllSubclassesDo: [ :class |
        | deprecatedClass |
        deprecatedClass := (class name allButFirst: 2) asSymbol.
        s nextPutAll:  class name, ' deprecatedAliases: { #', deprecatedClass, ' }.'.
		  s cr ] ] 

"

	OCIRPushFullClosure deprecatedAliases: { #IRPushFullClosure } in: #Pharo13.
	OCIRAccess deprecatedAliases: { #IRAccess } in: #Pharo13.
	OCIRPop deprecatedAliases: { #IRPop } in: #Pharo13.
	OCIRPushArray deprecatedAliases: { #IRPushArray } in: #Pharo13.
	OCIRTempVector deprecatedAliases: { #IRTempVector } in: #Pharo13.
	OCIRJump deprecatedAliases: { #IRJump } in: #Pharo13.
	OCIRSend deprecatedAliases: { #IRSend } in: #Pharo13.
	OCIRPushDup deprecatedAliases: { #IRPushDup } in: #Pharo13.
	OCIRPushLiteral deprecatedAliases: { #IRPushLiteral } in: #Pharo13.
	OCIRReturn deprecatedAliases: { #IRReturn } in: #Pharo13.
	OCIRPushReceiver deprecatedAliases: { #IRPushReceiver } in: #Pharo13.
	OCIRPushThisContext deprecatedAliases: { #IRPushThisContext } in: #Pharo13.
	OCIRLiteralVariableAccess deprecatedAliases: { #IRLiteralVariableAccess } in: #Pharo13.
	OCIRTempAccess deprecatedAliases: { #IRTempAccess } in: #Pharo13.
	OCIRInstVarAccess deprecatedAliases: { #IRInstVarAccess } in: #Pharo13.
	OCIRPushThisProcess deprecatedAliases: { #IRPushThisProcess } in: #Pharo13.
	OCIRJumpIf deprecatedAliases: { #IRJumpIf } in: #Pharo13.
	OCIRBlockReturnTop deprecatedAliases: { #IRBlockReturnTop } in: #Pharo13.
	OCIRReturnLiteral deprecatedAliases: { #IRReturnLiteral } in: #Pharo13.
	OCIRReturnReceiver deprecatedAliases: { #IRReturnReceiver } in: #Pharo13.
	OCIRReturnInstVar deprecatedAliases: { #IRReturnInstVar } in: #Pharo13.
	OCIRStoreLiteralVariable deprecatedAliases: { #IRStoreLiteralVariable } in: #Pharo13.
	OCIRPushLiteralVariable deprecatedAliases: { #IRPushLiteralVariable } in: #Pharo13.
	OCIRPopIntoLiteralVariable deprecatedAliases: { #IRPopIntoLiteralVariable } in: #Pharo13.
	OCIRRemoteTempAccess deprecatedAliases: { #IRRemoteTempAccess } in: #Pharo13.
	OCIRStoreTemp deprecatedAliases: { #IRStoreTemp } in: #Pharo13.
	OCIRPushTemp deprecatedAliases: { #IRPushTemp } in: #Pharo13.
	OCIRPopIntoTemp deprecatedAliases: { #IRPopIntoTemp } in: #Pharo13.
	OCIRPopIntoInstVar deprecatedAliases: { #IRPopIntoInstVar } in: #Pharo13.
	OCIRStoreInstVar deprecatedAliases: { #IRStoreInstVar } in: #Pharo13.
	OCIRPushInstVar deprecatedAliases: { #IRPushInstVar } in: #Pharo13.
	OCIRPushRemoteTemp deprecatedAliases: { #IRPushRemoteTemp } in: #Pharo13.
	OCIRPopIntoRemoteTemp deprecatedAliases: { #IRPopIntoRemoteTemp } in: #Pharo13.
	OCIRStoreRemoteTemp deprecatedAliases: { #IRStoreRemoteTemp } in: #Pharo13.
	OCIRInstruction deprecatedAliases: { #IRInstruction } in: #Pharo13.
	OCASTCache deprecatedAliases: { #ASTCache } in: #Pharo14.
	
	FileException deprecatedAliases: { #FileSystemError } in: #Pharo14.

	OCASTCache deprecatedAliases: { #ASTCache } in: #Pharo14.

OCIRPrinterVisitor deprecatedAliases: { #IRPrinter } in: #Pharo14.
OCIRTranslatorVisitor deprecatedAliases: { #IRTranslator } in: #Pharo14.
OCIRVisitor deprecatedAliases: { #IRVisitor } in: #Pharo14.
OCIRBuilderTest deprecatedAliases: { #IRBuilderTest} in: #Pharo14.
OCIRBytecodeGenerator deprecatedAliases: { #IRBytecodeGenerator} in: #Pharo14.
OCIRBuilder deprecatedAliases: { #IRBuilder} in: #Pharo13.

	"Kernel classes cannot declare their aliases in their class initialization: the bootstrap does not hold the Deprecation package"
	Package deprecatedAliases: { #RPackage } in: #Pharo12.
	PackageConflictError deprecatedAliases: { #RPackageConflictError } in: #Pharo12.
	PackageOrganizer deprecatedAliases: { #RPackageOrganizer } in: #Pharo12.
	PackageTag deprecatedAliases: { #RPackageTag } in: #Pharo12.
	PseudoVariable deprecatedAliases: { #ReservedVariable } in: #Pharo12.
	MessageNotUnderstood deprecatedAliases: { #VariableNotDeclared } in: #Pharo12.
	ShiftClassBuilder deprecatedAliases: { #FluidBuilder . #FluidClassBuilder . #FluidTraitBuilder } in: #Pharo12.
	ShiftClassSideBuilder deprecatedAliases: { #FluidClassSideClassBuilder . #FluidClassSideTraitBuilder } in: #Pharo12.
	ShSuperclassChangeDetector deprecatedAliases: { #ShSuperclassChangedDetector } in: #Pharo12.
	PackageAnnouncement deprecatedAliases: { #RPackageAnnouncement } in: #Pharo12.
	PackageAdded deprecatedAliases: { #RPackageRegistered } in: #Pharo12.
	PackageRemoved deprecatedAliases: { #RPackageUnregistered } in: #Pharo12.
	PackageRenamed deprecatedAliases: { #RPackageRenamed } in: #Pharo12.
	PackageTagAnnouncement deprecatedAliases: { #ClassTagAnnouncement } in: #Pharo12.
	PackageTagAdded deprecatedAliases: { #ClassTagAdded . #CategoryAdded } in: #Pharo12.
	PackageTagRemoved deprecatedAliases: { #ClassTagRemoved . #CategoryRemoved } in: #Pharo12.
	PackageTagRenamed deprecatedAliases: { #ClassTagRenamed . #CategoryRenamed } in: #Pharo12.
	ClassRepackaged deprecatedAliases: { #ClassRecategorized } in: #Pharo12.
	ProtocolAnnouncement deprecatedAliases: { #ClassReorganized } in: #Pharo12.

	Initialized := true
]

{ #category : 'accessing' }
BaselineOfBasicTools >> project [

	^ super project
		  loadType: #atomic;
		  yourself
]

{ #category : 'dependencies' }
BaselineOfBasicTools >> specRefactoring: spec [
	
	"Package used to rename #defaultSpec methods to #defaultLayout.
	Should be removed once users of #defaultSpec are migrated."
	
	spec baseline: 'SpecRefactoring' with: [
		spec 
			repository: (self class environment at: #BaselineOfPharo) specRepository;
			className: 'BaselineOfSpec2';
			loads: #('Spec2-Transformations') ]
]
