"
Unit tests for `StartupPreferencesHandler` and `StartupPreferencesLoader` verifying that `startup.st` is resolved in the image directory rather than an arbitrary shell working directory.
"
Class {
	#name : 'StartupPreferencesHandlerTest',
	#superclass : 'TestCase',
	#category : 'StartupPreferences-Tests-Utilities',
	#package : 'StartupPreferences-Tests',
	#tag : 'Utilities'
}

{ #category : 'tests' }
StartupPreferencesHandlerTest >> testLookInImageFolderUsesImageDirectoryNotWorkingDirectory [
	| sandbox fakeImageDir loaderClass handlerClass handler loader expectedStartup found |
	self assert: StartupPreferencesLoader preferencesImageFolder equals: FileLocator imageDirectory resolve.

	sandbox := FileReference newTempFilePrefix: 'pharo-startup-pref-' suffix: 'dir'.
	fakeImageDir := sandbox / 'image-dir'.
	[
		fakeImageDir ensureCreateDirectory.
		loaderClass := StartupPreferencesLoader newAnonymousSubclass.
		loaderClass classSide
			addInstVarNamed: 'folder';
			compile: 'preferencesImageFolder ^ folder'.
		loaderClass instVarNamed: 'folder' put: fakeImageDir.
		handlerClass := StartupPreferencesHandler newAnonymousSubclass
			addInstVarNamed: 'loaderCls';
			compile: 'preferencesLoaderClass ^ loaderCls';
			yourself.
		handler := handlerClass new
			instVarNamed: 'loaderCls' put: loaderClass;
			yourself.

		self assert: handler lookInImageFolder isNil.

		loader := loaderClass basicNew initialize.
		loader addAtStartupInImageDirectory: {
			StartupAction name: 'test-image-action' code: [ ] }.
		expectedStartup := fakeImageDir / StartupPreferencesLoader startupScriptName.
		self assert: expectedStartup exists.

		found := handler lookInImageFolder.
		self assert: found isNotNil.
		self assert: (found collect: #resolve) asArray equals: { expectedStartup resolve }.

		loader removeScriptFromImageDirectory.
		self deny: expectedStartup exists ]
		ensure: [ sandbox ensureDeleteAll ]
]
