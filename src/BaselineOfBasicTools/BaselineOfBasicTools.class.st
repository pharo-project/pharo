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
	"This should be removed in Pharo 14 or 15 or 17 since it's added in Pharo 13."
	
  	OCParser deprecatedAliases: { #RBParser }.
	OCScanner deprecatedAliases: { #RBScanner }.
	OCPatternScanner deprecatedAliases: { #RBPatternScanner }.
	OCPatternParser deprecatedAliases: { #RBPatternParser }.
	
	"Still used by NewTools, Iceberg, Sindarin, LibGit and MCP"
	OCLiteralNode deprecatedAliases: { #RBLiteralNode }.
	OCLiteralValueNode deprecatedAliases: { #RBLiteralValueNode }.
	OCSequenceNode deprecatedAliases: { #RBSequenceNode }.
	OCParseTreeSearcher deprecatedAliases: { #RBParseTreeSearcher }.
	OCBlockReplaceRule deprecatedAliases: { #RBBlockReplaceRule }.
	OCParseTreeRewriter deprecatedAliases: { #RBParseTreeRewriter }.

	OCASTCache deprecatedAliases: { #ASTCache }.
	
	"Next line is added in Pharo14 and should be removed in Pharo 15 or 16 or even 17"
	FileException deprecatedAliases: { #FileSystemError }.

	OCASTCache deprecatedAliases: { #ASTCache }.

OCIRPrinterVisitor deprecatedAliases: { #IRPrinter }.
OCIRTranslatorVisitor deprecatedAliases: { #IRTranslator }.
OCIRVisitor deprecatedAliases: { #IRVisitor }.
OCIRBuilderTest deprecatedAliases: { #IRBuilderTest}.
OCIRBytecodeGenerator deprecatedAliases: { #IRBytecodeGenerator}.

	Initialized := true
]

{ #category : 'accessing' }
BaselineOfBasicTools >> project [

	^ super project
		  loadType: #atomic;
		  yourself
]
