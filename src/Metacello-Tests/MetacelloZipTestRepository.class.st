"
I am a repository for tests that is read from the zip of each version, as those of GitHub. I have a cache of my own, so the tests do not change the cache of `MCGitHubRepository`.
"
Class {
	#name : 'MetacelloZipTestRepository',
	#superclass : 'MCGitBasedNetworkRepository',
	#category : 'Metacello-Tests',
	#package : 'Metacello-Tests'
}

{ #category : 'accessing' }
MetacelloZipTestRepository class >> basicDescription [

	^ 'ziptest'
]

{ #category : 'initialization' }
MetacelloZipTestRepository class >> forgetCache [

	self cacheDirectory: nil.
	self flushDownloadCache
]
