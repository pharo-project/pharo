"
This baseline is used to generate Pharo images from the local clone of pharo-project/pharo repository. 

Depends on:
- BaselineOfUI

Load type: 
- atomic

Installs:
- SUnit UI
- Nautilus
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
				baseline: 'MorphicDesktop' with: [ spec loads: #( 'Settings-Polymorph' ) ];
				baseline: 'UnifiedFFI';
				baseline: 'UIInfrastructure';
				baseline: 'UI';
				baseline: 'Reflectivity';
				baseline: 'DebugPoints';
				baseline: 'DebuggerCLI' with: [ spec loads: #('Core' 'Tests') ];
				baseline: 'Athens' with: [ spec loads: 'Cairo-core' ].
			spec package: 'Tool-ExternalBrowser'.
			spec baseline: 'EnlumineurFormatter' with: [ spec loads: 'Core' ].
			spec package: 'System-Changes'.
			spec package: 'Tool-Profilers' with: [ spec requires: #( 'MorphicWidgets' 'UnifiedFFI' ) ].
			spec package: 'Tool-Profilers-Tests' with: [ spec requires: #( 'Tool-Profilers' ) ].
			spec package: 'CodeExport'.
			spec package: 'System-Sources-Tests'. "<= Not sure this one should be here but it is where the classes were loaded before been extracted from Tests package."

			spec package: 'ClassDefinitionPrinters-Tests'.
			spec package: 'Network-Mail' with: [ spec requires: #( 'UIInfrastructure' ) ].
			spec package: 'Network-Mail-Tests' with: [ spec requires: #( 'Network-Mail' ) ].
			spec baseline: 'Refactoring' with: [ spec loads: #( 'Core' 'Refactoring-CompilerSupport' 'Refactoring-CompilerSupport-Tests' ) ].
					
			spec baseline: 'RefactoringUI' with: [ spec loads: #( 'Core' 'Tests' ) ].		

			spec package: 'Monticello-BackwardCompatibility'.
			spec package: 'MonticelloFileServices'.

			spec baseline: 'MorphicWidgets' with: [ spec loads: 'Tool-Diff' ].
			spec package: 'Tool-ImageCleaner' with: [ spec requires: #( 'MorphicDesktop' 'UIInfrastructure' ) ].
			spec package: 'Tool-ImageCleaner-Tests' with: [ spec requires: #( 'Tool-ImageCleaner' ) ].
			spec baseline: 'ToolProjects' with: [ spec loads: #( 'Core' ) ].
			spec package: 'Tools'.

			spec group: 'Tests' with:
				#( 'ClassDefinitionPrinters-Tests' 'Network-Mail-Tests' 'System-Sources-Tests' 'Tool-ImageCleaner-Tests' 'Tool-Profilers-Tests' ) ]
]

{ #category : 'actions' }
BaselineOfBasicTools >> postload: loader package: packageSpec [
	"Ignore pre and post loads if already executed"

	Initialized = true ifTrue: [ ^ self ].
	
  	OCParser deprecatedAliases: { #RBParser } in: #Pharo14.
	OCScanner deprecatedAliases: { #RBScanner } in: #Pharo14.
	OCPatternScanner deprecatedAliases: { #RBPatternScanner } in: #Pharo14.
	OCPatternParser deprecatedAliases: { #RBPatternParser } in: #Pharo14.

	OCASTCache deprecatedAliases: { #ASTCache } in: #Pharo14.
	
	FileException deprecatedAliases: { #FileSystemError } in: #Pharo14.

	OCASTCache deprecatedAliases: { #ASTCache } in: #Pharo14.

OCIRPrinterVisitor deprecatedAliases: { #IRPrinter } in: #Pharo14.
OCIRTranslatorVisitor deprecatedAliases: { #IRTranslator } in: #Pharo14.
OCIRVisitor deprecatedAliases: { #IRVisitor } in: #Pharo14.
OCIRBytecodeGenerator deprecatedAliases: { #IRBytecodeGenerator } in: #Pharo14.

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
