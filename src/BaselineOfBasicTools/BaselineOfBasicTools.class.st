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
	spec for: #common do: [
			spec postLoadDoIt: #postload:package:.

			spec
				baseline: 'Traits' with: [ spec loads: 'core-traits' ];
				baseline: 'SUnit' with: [ spec loads: 'Core' ];
				baseline: 'Debugging' with: [ spec loads: 'Core' ];
				baseline: 'UnifiedFFI';
				baseline: 'ThreadedFFI';
				baseline: 'UIInfrastructure';
				baseline: 'UI';
				baseline: 'Reflectivity';
				baseline: 'DebugPoints';
				baseline: 'DebuggerCLI' with: [ spec loads: #('Core' 'Tests') ];
				baseline: 'Athens' with: [ spec loads: 'Cairo-core' ].
			spec package: 'Tool-ExternalBrowser'.
			spec baseline: 'EnlumineurFormatter' with: [ spec loads: 'Core' ].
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
			spec baseline: 'Refactoring' with: [ spec loads: #( 'Core' 'Refactoring-CompilerSupport' 'Refactoring-CompilerSupport-Tests' ) ].
					
			spec baseline: 'RefactoringUI' with: [ spec loads: #( 'Core' 'Tests' ) ].		

			spec package: 'Monticello-BackwardCompatibility'.
			spec package: 'MonticelloFileServices'.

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
	
	"Still used by NewTools, Iceberg, Sindarin, LibGit and MCP"
	OCLiteralNode deprecatedAliases: { #RBLiteralNode } in: #Pharo13.
	OCLiteralValueNode deprecatedAliases: { #RBLiteralValueNode } in: #Pharo13.
	OCSequenceNode deprecatedAliases: { #RBSequenceNode } in: #Pharo13.
	OCParseTreeSearcher deprecatedAliases: { #RBParseTreeSearcher } in: #Pharo13.
	OCBlockReplaceRule deprecatedAliases: { #RBBlockReplaceRule } in: #Pharo13.
	OCParseTreeRewriter deprecatedAliases: { #RBParseTreeRewriter } in: #Pharo13.

	OCASTCache deprecatedAliases: { #ASTCache } in: #Pharo14.
	
	FileException deprecatedAliases: { #FileSystemError } in: #Pharo14.

	OCASTCache deprecatedAliases: { #ASTCache } in: #Pharo14.

OCIRPrinterVisitor deprecatedAliases: { #IRPrinter } in: #Pharo14.
OCIRTranslatorVisitor deprecatedAliases: { #IRTranslator } in: #Pharo14.
OCIRVisitor deprecatedAliases: { #IRVisitor } in: #Pharo14.
OCIRBuilderTest deprecatedAliases: { #IRBuilderTest } in: #Pharo14.
OCIRBytecodeGenerator deprecatedAliases: { #IRBytecodeGenerator } in: #Pharo14.

	Initialized := true
]

{ #category : 'accessing' }
BaselineOfBasicTools >> project [

	^ super project
		  loadType: #atomic;
		  yourself
]
