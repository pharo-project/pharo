"
This baseline describes packages included in the bootstrapped Pharo image. 

It is not supposed to be part of bootstrapped image because it is dependent on Metacello.

This baseline includes several utility methods required to prepare data for the bootstrapping and initial image initialization.
"
Class {
	#name : 'BaselineOfPharoBootstrap',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfPharoBootstrap',
	#package : 'BaselineOfPharoBootstrap'
}

{ #category : 'accessing' }
BaselineOfPharoBootstrap class >> kernelPackageNames [
	"The packages Espell bootstraps: the Core group of BaselineOfKernel"

	^ BaselineOfKernel corePackageNames
]

{ #category : 'baselines' }
BaselineOfPharoBootstrap >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'Kernel-Core' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfKernel';
				loads: #( 'Core' ) ].
		spec baseline: 'Kernel-Additional' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfKernel';
				loads: #( 'AdditionalPackages' ) ].

		spec baseline: 'Hermes' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].
		spec baseline: 'HermesExtensions' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfHermes';
				loads: #( 'Hermes-Extensions' ) ].

		spec baseline: 'Compiler' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].

		"ExternalObject class>>initialize recreates the special objects array, which gives the VM
		the PrimitiveError prototype for OS errors. File primitives need it to signal file errors."
		spec baseline: 'FFIKernel' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].

		spec baseline: 'FileSystem' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].

		BaselineOfTraits corePackageNames do: [ :package | spec package: package ].

		spec baseline: 'Metacello' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				className: 'BaselineOfMetacello';
				loads: #( 'Core' ) ].

		spec group: 'TraitGroup' with: BaselineOfTraits corePackageNames.

		"Group of packages to load with Hermes."
		spec
			group: 'ToLoadByHermes'
			with: { 'Kernel-Additional'. 'HermesExtensions'. 'Compiler'. 'FFIKernel'. 'FileSystem'. 'TraitGroup'. 'Metacello' }.

		"Group of packages to export as MCZ"
		spec group: 'ToExportAsMCZ' with: { 'Kernel-Core'. 'Hermes'. 'ToLoadByHermes' } ]
]
