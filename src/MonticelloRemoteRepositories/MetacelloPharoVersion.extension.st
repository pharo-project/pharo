Extension { #name : 'MetacelloPharoVersion' }

{ #category : '*MonticelloRemoteRepositories' }
MetacelloPharoVersion >> gitHubRepositoryFor: aRepositorySpec [
	"The zip-downloaded GitHub repository holding the Pharo version. It lives here because Pharo 14 installs Metacello in the bootstrap, before the remote repositories"

	^ MCGitHubRepository location: aRepositorySpec description
]
