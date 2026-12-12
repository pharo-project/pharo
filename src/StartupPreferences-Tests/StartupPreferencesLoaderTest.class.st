"
I test StartupPreferencesLoader: it finds the startup scripts in the preferences folders of the system settings.
"
Class {
	#name : 'StartupPreferencesLoaderTest',
	#superclass : 'TestCase',
	#category : 'StartupPreferences-Tests',
	#package : 'StartupPreferences-Tests'
}

{ #category : 'tests' }
StartupPreferencesLoaderTest >> testPreferencesGeneralFolderIsTheSettingsOne [

	self assert: StartupPreferencesLoader preferencesGeneralFolder equals: SettingsManager preferencesGeneralFolder
]

{ #category : 'tests' }
StartupPreferencesLoaderTest >> testPreferencesVersionFolderIsTheSettingsOne [

	self assert: StartupPreferencesLoader preferencesVersionFolder equals: SettingsManager preferencesVersionFolder
]
