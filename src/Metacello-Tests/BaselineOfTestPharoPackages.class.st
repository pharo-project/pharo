"
I am a test baseline with a package that the image has and a package that it does not have. Each one has a postLoad, which tells the loader its name.
"
Class {
	#name : 'BaselineOfTestPharoPackages',
	#superclass : 'BaselineOf',
	#category : 'Metacello-Tests-Specs',
	#package : 'Metacello-Tests',
	#tag : 'Specs'
}

{ #category : 'baselines' }
BaselineOfTestPharoPackages >> baseline: spec [

	<baseline>
	spec for: #common do: [
			spec
				package: 'Metacello-Core' with: [ spec postLoadDoIt: #postLoad:package: ];
				package: 'TestPackageNotInTheImage' with: [ spec postLoadDoIt: #postLoad:package: ] ]
]

{ #category : 'actions' }
BaselineOfTestPharoPackages >> postLoad: aLoadTarget package: aPackageSpec [

	aLoadTarget loader postLoaded: aPackageSpec name
]
