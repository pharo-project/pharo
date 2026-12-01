Class {
	#name : 'BaselineOfCompiler',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCompiler',
	#package : 'BaselineOfCompiler'
}

{ #category : 'accessing' }
BaselineOfCompiler class >> testsPackageNames [

	^ self packagesOfGroupNamed: #Tests
]

{ #category : 'baselines' }
BaselineOfCompiler >> baseline: spec [

	<baseline>
	| repository |
	repository := self packageRepositoryURLForSpec: spec.

	spec for: #common do: [
		spec baseline: 'CollectionsTests' with: [
			spec
				repository: repository;
				className: 'BaselineOfCollections';
				loads: #( 'Collections-Abstract-Tests' 'Collections-Unordered-Tests' 'Collections-Support-Tests' ) ].

		spec baseline: 'Collections' with: [
			spec
				repository: repository;
				className: 'BaselineOfCollections';
				loads: #( 'Collections-Stack' 'Collections-Atomic' 'Collections-Arithmetic' ) ].

		spec baseline: 'KernelTests' with: [
			spec
				repository: repository;
				className: 'BaselineOfKernel';
				loads: #( 'Kernel-Tests' 'System-Time-Tests' ) ].

		spec baseline: 'CoreTraits' with: [
			spec
				repository: repository;
				className: 'BaselineOfTraits';
				loads: #( 'core-traits' ) ].

		spec baseline: 'ClapTests' with: [
			spec
				repository: repository;
				className: 'BaselineOfClap';
				loads: #( 'Tests' ) ].

		spec baseline: 'SystemVersion' with: [
			spec
				repository: repository;
				loads: #( 'Core' ) ].

		spec
			package: 'ClassDefinitionPrinters';
			package: 'CodeExport';
			package: 'CodeExport-Tests' with: [ spec requires: #( 'CodeExport' ) ];
			package: 'CodeImport' with: [ spec requires: #( 'AST-Core' 'CodeExport' 'OpalCompiler-Core' ) ];
			package: 'CodeImport-Commands' with: [ spec requires: #( 'AST-Core' 'CodeImport' 'OpalCompiler-Core' ) ];
			package: 'CodeImport-Tests' with: [
				spec requires:
					#( 'AST-Core' 'AST-Core-Tests' 'ClapTests' 'ClassDefinitionPrinters' 'CodeExport' 'CodeImport' 'CodeImport-Commands'
					   'OpalCompiler-Core' ) ];
			package: 'ParseTreeRewriter' with: [ spec requires: #( 'AST-Core' ) ];
			package: 'Deprecation' with: [ spec requires: #( 'AST-Core' 'ParseTreeRewriter' 'SystemVersion' ) ];
			package: 'AST-Core';
			package: 'OpalCompiler-Core' with: [ spec requires: #( 'AST-Core' 'Collections' ) ];
			package: 'DebugInfo' with: [ spec requires: #( 'OpalCompiler-Core' ) ];
			package: 'Kernel-Extended-Tests' with: [ spec requires: #( 'CoreTraits' 'Deprecation' 'KernelTests' 'OpalCompiler-Core' ) ];
			package: 'Kernel-Tests-WithCompiler' with: [ spec requires: #( 'CollectionsTests' 'KernelTests' 'OpalCompiler-Core' ) ];
			package: 'AST-Core-Tests' with: [ spec requires: #( 'AST-Core' 'OpalCompiler-Core' 'ParseTreeRewriter' ) ];
			package: 'OpalCompiler-Tests'
			with: [ spec requires: #( 'AST-Core' 'AST-Core-Tests' 'OpalCompiler-Core' 'ParseTreeRewriter' ) ];
			package: 'DebugInfo-Tests' with: [ spec requires: #( 'DebugInfo' ) ].

		spec
			group: 'Core'
			with:
				{ 'AST-Core'. 'Collections'. 'ClassDefinitionPrinters'. 'CodeExport'. 'CodeImport'. 'CodeImport-Commands'.
				'DebugInfo'. 'OpalCompiler-Core'. 'ParseTreeRewriter'. 'Deprecation' };
			group: 'Tests'
			with: { 'Kernel-Extended-Tests'. 'Kernel-Tests-WithCompiler'. 'AST-Core-Tests'. 'OpalCompiler-Tests'. 'DebugInfo-Tests'.
				'CodeImport-Tests'. 'CodeExport-Tests' } ]
]
