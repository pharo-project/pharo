"
Open a browser on the packages of the image that depend on the selected packages.

I open a `StPackageDependenciesPresenter` on the dependants of the packages. Finding the dependants analyses all the packages of the image, so it takes a few seconds.
"
Class {
	#name : 'ClyOpenDependantsBrowserCommand',
	#superclass : 'SycPackageCommand',
	#category : 'Calypso-SystemPlugins-DependencyAnalyser-Browser',
	#package : 'Calypso-SystemPlugins-DependencyAnalyser-Browser'
}

{ #category : 'execution' }
ClyOpenDependantsBrowserCommand >> executeRefactoring [

	(StPackageDependenciesPresenter onDependantsOfPackagesNamed: (packages collect: [ :package | package name ])) open
]

{ #category : 'accessing' }
ClyOpenDependantsBrowserCommand >> name [

	^ 'Browse dependants'
]
