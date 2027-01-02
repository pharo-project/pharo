Extension { #name : 'ClyClass' }

{ #category : '*SystemCommands-NewTools' }
ClyClass class >> systemCommandsNewToolsCommandsIn: aCommandMap [

	<calypsoCommands>
	(aCommandMap contextMenu group: SycClassScopesMenuGroup) add: SycAddClassesScopeCommand order: 10
]
