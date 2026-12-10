"
I select all packages in the package list of DrTests.
"
Class {
	#name : 'DTPackagesSelectAllCommand',
	#superclass : 'DTPackagesCommand',
	#category : 'DrTests-Commands',
	#package : 'DrTests',
	#tag : 'Commands'
}

{ #category : 'defaults' }
DTPackagesSelectAllCommand class >> defaultName [

	^ 'Select all'
]

{ #category : 'executing' }
DTPackagesSelectAllCommand >> execute [

	self context selectAllInPackageList
]
