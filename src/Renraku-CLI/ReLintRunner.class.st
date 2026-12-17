"
I run Renraku rules on packages and answer the critiques they report: packages, classes of both sides, methods (extensions included) and their nodes, as each rule checks.

	(ReLintRunner packages: { 'Kernel' asPackage }) critiques.
	(ReLintRunner packages: packages rules: { ReGuardClauseRule }) critiques.

The lint command (ClapLintRunner) prints them from a shell, for CI.
"
Class {
	#name : 'ReLintRunner',
	#superclass : 'Object',
	#instVars : [
		'packages',
		'rules'
	],
	#category : 'Renraku-CLI-Core',
	#package : 'Renraku-CLI',
	#tag : 'Core'
}

{ #category : 'instance creation' }
ReLintRunner class >> packages: packages [
	"Every visible rule of the image on packages"

	^ self packages: packages rules: (ReAbstractRule allSubclasses select: #isVisible)
]

{ #category : 'instance creation' }
ReLintRunner class >> packages: packages rules: ruleClasses [

	^ self new setPackages: packages rules: ruleClasses
]

{ #category : 'instance creation' }
ReLintRunner class >> rulesDefinedIn: packages [
	"The visible rules whose class is defined in one of packages"

	^ ReAbstractRule allSubclasses select: [ :each | each isVisible and: [ packages includes: each package ] ]
]

{ #category : 'running' }
ReLintRunner >> critiques [
	"What my rules report on the classes and methods of my packages, both sides"

	| critiques |
	critiques := OrderedCollection new.
	rules do: [ :ruleClass | self critiquesOf: ruleClass new into: critiques ].
	^ critiques asArray
]

{ #category : 'running' }
ReLintRunner >> critiquesOf: aRule into: critiques [
	"Packages, then classes, then methods with their extensions, then their nodes, as aRule checks them"

	| report |
	report := [ :critique | critiques add: critique ].
	packages do: [ :package |
			aRule class checksPackage ifTrue: [ aRule check: package forCritiquesDo: report ].
			aRule class checksClass ifTrue: [
					package definedClasses do: [ :class |
							aRule check: class instanceSide forCritiquesDo: report.
							aRule check: class classSide forCritiquesDo: report ] ].
			package methods do: [ :method |
					aRule class checksMethod ifTrue: [ aRule check: method forCritiquesDo: report ].
					aRule class checksNode ifTrue: [ method ast nodesDo: [ :node | aRule check: node forCritiquesDo: report ] ] ] ]
]

{ #category : 'accessing' }
ReLintRunner >> packages [

	^ packages
]

{ #category : 'accessing' }
ReLintRunner >> rules [

	^ rules
]

{ #category : 'initialization' }
ReLintRunner >> setPackages: aCollection rules: ruleClasses [

	packages := aCollection asArray.
	rules := ruleClasses asArray
]
