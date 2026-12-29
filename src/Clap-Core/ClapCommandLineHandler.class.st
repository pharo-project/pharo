"
I hook Clap into the existing command-line handlers system.
"
Class {
	#name : 'ClapCommandLineHandler',
	#superclass : 'CommandLineHandler',
	#category : 'Clap-Core-Pharo-Integration',
	#package : 'Clap-Core',
	#tag : 'Pharo-Integration'
}

{ #category : 'class initialization' }
ClapCommandLineHandler class >> initialize [
	
	self registerAsCommandLinehandler
]

{ #category : 'activation' }
ClapCommandLineHandler >> activateCommand [

	self isInteractiveAndNoArguments ifTrue: [ ^ self ].
	
	ClapContext executeWithPragmaCommandsAndArguments: self commandLine arguments
]

{ #category : 'activation' }
ClapCommandLineHandler >> newClapContext [

	^ ClapContext withPragmaCommands
		arguments: self commandLine arguments;
		yourself
]

{ #category : 'password' }
ClapCommandLineHandler >> requiresDeploymentPassword [

	hadPreferencesOverride ifTrue: [ ^ true ].
	self isInteractiveAndNoArguments ifTrue: [ ^ false ].
	^ [
		| context |
		context := self newClapContext.
		context match isMismatch
			ifTrue: [ true ]
			ifFalse: [ context command class requireDeploymentPassword ] ]
		on: Error
		do: [ true ]
]
