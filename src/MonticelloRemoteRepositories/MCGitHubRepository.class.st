Class {
	#name : 'MCGitHubRepository',
	#superclass : 'MCGitBasedNetworkRepository',
	#classVars : [
		'CacheDirectory',
		'DownloadCache'
	],
	#category : 'MonticelloRemoteRepositories',
	#package : 'MonticelloRemoteRepositories'
}

{ #category : 'accessing' }
MCGitHubRepository class >> basicDescription [
  ^ 'github'
]

{ #category : 'instance creation' }
MCGitHubRepository class >> basicFromUrl: aZnUrl [ 
	^ self location: aZnUrl asString
]

{ #category : 'private' }
MCGitHubRepository class >> cacheDirectory [
  "use class var to survive upgrade when MCGitHubRepository moved to subclass of MCGitBasedRepository"

  self resetCacheDirectoryIfInvalid.
  ^ CacheDirectory ifNil: [ self defaultCacheDirectory ].
]

{ #category : 'private' }
MCGitHubRepository class >> cacheDirectory: aDirectory [
  "use class var to survive upgrade when MCGitHubRepository moved to subclass of MCGitBasedRepository"

  CacheDirectory := aDirectory
]

{ #category : 'instance creation' }
MCGitHubRepository class >> createRepositoryFromSpec: aRepositorySpec [

	^ self location: aRepositorySpec description
]

{ #category : 'accessing' }
MCGitHubRepository class >> downloadCache [
  "use class var to survive upgrade when MCGitHubRepository moved to subclass of MCGitBasedRepository"

  DownloadCache ifNil: [ DownloadCache := Dictionary new ].
  ^ DownloadCache
]

{ #category : 'initialization' }
MCGitHubRepository class >> flushDownloadCache [
  "use class var to survive upgrade when MCGitHubRepository moved to subclass of MCGitBasedRepository"

  "self flushDownloadCache"

  DownloadCache := nil
]

{ #category : 'class initialization' }
MCGitHubRepository class >> initialize [
	"This class needs to be initialized the same way that its superclass"

	self flushDownloadCache.
	self resetCacheDirectoryIfInvalid.
	SessionManager default registerNetworkClassNamed: self name
]

{ #category : 'testing' }
MCGitHubRepository class >> isAvailableFor: type [
	^ type = 'github'
]

{ #category : 'testing' }
MCGitHubRepository class >> isEnabled [

	^true
]

{ #category : 'private' }
MCGitHubRepository class >> projectZipUrlFor: projectPath versionString: versionString [
  ^ 'https://github.com/' , projectPath , '/zipball/' , versionString
]

{ #category : 'private' }
MCGitHubRepository class >> resetCacheDirectoryIfInvalid [
	"use class var to survive upgrade when MCGitHubRepository moved to subclass of MCGitBasedRepository"

	"Reset if invalid"

	CacheDirectory isNotNil and: [ (self fileUtils directoryExists: CacheDirectory) ifFalse: [ CacheDirectory := nil ] ]
]

{ #category : 'accessing' }
MCGitHubRepository class >> urlSchemes [
	^ #(github)
]

{ #category : 'accessing' }
MCGitHubRepository >> httpsUrl [
	^ 'https://github.com/', projectPath, '.git'
]

{ #category : 'private' }
MCGitHubRepository >> projectTagsUrlFor: projectPath2 [
  ^ 'https://api.github.com/repos/' , projectPath2 , '/tags'
]

{ #category : 'accessing' }
MCGitHubRepository >> scpUrl [
	^ 'git@github.com:', projectPath, '.git'
]
