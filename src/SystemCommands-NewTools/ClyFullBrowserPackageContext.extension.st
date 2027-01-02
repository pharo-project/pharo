Extension { #name : 'ClyFullBrowserPackageContext' }

{ #category : '*SystemCommands-NewTools' }
ClyFullBrowserPackageContext class >> systemCommandsNewToolsCommandsIn: aCommandMap [

	<calypsoCommands>
	aCommandMap contextMenu add: SycAddPackagesScopeCommand
]
