"
SUnit tests for file handles, the tests may be found in superclass
"
Class {
	#name : 'FileHandleTest',
	#superclass : 'FileSystemHandleTest',
	#category : 'FileSystem-Disk-Tests-Base',
	#package : 'FileSystem-Disk-Tests',
	#tag : 'Base'
}

{ #category : 'running' }
FileHandleTest >> createFileSystem [
	^ FileSystem store: DiskStore activeClass createDefault
]

{ #category : 'tests' }
FileHandleTest >> testCloseUnregistersFromFinalizationRegistryAndIsIdempotent [

	| fileHandle |
	fileHandle := (filesystem * 'close-reg-probe') openWritable: true.
	[
		fileHandle at: 1 put: 65.
		self assert: fileHandle isOpen.
		self assert: (FileHandle registry includes: fileHandle).
		fileHandle close.
		self deny: fileHandle isOpen.
		self deny: (FileHandle registry includes: fileHandle).
		fileHandle close.
		self deny: fileHandle isOpen ]
		ensure: [
			fileHandle ensureClosed.
			(filesystem * 'close-reg-probe') ensureDelete ]
]

{ #category : 'tests' }
FileHandleTest >> testStartUpReassignsReopenedIdAndFailsSilentlyWhenMissing [

	| probeRef fileHandle readOnlyHandle |
	probeRef := filesystem * 'startup-probe'.
	fileHandle := probeRef openWritable: true.
	[
		fileHandle at: 1 write: #[ 10 20 30 ] startingAt: 1 count: 3.
		fileHandle close.
		self deny: fileHandle isOpen.

		fileHandle startUp.
		self assert: fileHandle isOpen.
		self assert: (fileHandle at: 2) equals: 20.
		fileHandle close.

		probeRef ensureDelete.
		readOnlyHandle := FileHandle on: probeRef writable: false.
		readOnlyHandle startUp.
		self deny: readOnlyHandle isOpen ]
		ensure: [
			fileHandle ensureClosed.
			probeRef ensureDelete ]
]
