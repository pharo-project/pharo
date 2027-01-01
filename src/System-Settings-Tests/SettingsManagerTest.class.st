"
I test SettingsManager: building the system settings, storing and loading settings.
The settings I use are declared on my class side and read and write my class-side testValue and otherTestValue.
"
Class {
	#name : 'SettingsManagerTest',
	#superclass : 'TestCase',
	#instVars : [
		'manager'
	],
	#classInstVars : [
		'testValue',
		'otherTestValue'
	],
	#category : 'System-Settings-Tests',
	#package : 'System-Settings-Tests'
}

{ #category : 'settings' }
SettingsManagerTest class >> groupSettingsOn: aBuilder [

	<settings_manager_test_groups>
	(aBuilder group: #testGroup) label: 'Test group'
]

{ #category : 'settings' }
SettingsManagerTest class >> groupedSettingsOn: aBuilder [
	"Declared apart from its group, as settings of other packages are"

	<settings_manager_test_groups>
	(aBuilder setting: #groupedValue)
		parentName: #testGroup;
		readBlock: [ testValue ];
		writeBlock: [ :value | testValue := value ];
		defaultValue: 1
]

{ #category : 'settings' }
SettingsManagerTest class >> managerSettingsOn: aBuilder [

	<settings_manager_test_data>
	(aBuilder setting: #testValue)
		readBlock: [ testValue ];
		writeBlock: [ :value | testValue := value ];
		defaultValue: 1.
	(aBuilder setting: #otherTestValue)
		readBlock: [ otherTestValue ];
		writeBlock: [ :value | otherTestValue := value ];
		defaultValue: 10
]

{ #category : 'settings' }
SettingsManagerTest class >> orphanSettingsOn: aBuilder [
	"The parent of the first setting is not declared, as when the package of its group is not loaded"

	<settings_manager_test_orphans>
	(aBuilder setting: #orphanValue)
		parentName: #undeclaredGroup;
		readBlock: [ testValue ];
		writeBlock: [ :value | testValue := value ];
		defaultValue: 1.
	(aBuilder setting: #otherTestValue)
		readBlock: [ otherTestValue ];
		writeBlock: [ :value | otherTestValue := value ];
		defaultValue: 10
]

{ #category : 'accessing' }
SettingsManagerTest class >> otherTestValue: anObject [

	otherTestValue := anObject
]

{ #category : 'accessing' }
SettingsManagerTest class >> testValue [

	^ testValue
]

{ #category : 'accessing' }
SettingsManagerTest class >> testValue: anObject [

	testValue := anObject
]

{ #category : 'running' }
SettingsManagerTest >> setUp [

	super setUp.
	manager := SettingsManager forPragmaNamed: #settings_manager_test_data.
	manager settingsFile: FileSystem memory root / 'preferences.ston'
]

{ #category : 'helpers' }
SettingsManagerTest >> storedIdentifiers [

	^ manager allStoredSettings collect: [ :each | each settingNodeIdentifier ]
]

{ #category : 'running' }
SettingsManagerTest >> tearDown [

	self class
		testValue: nil;
		otherTestValue: nil.
	super tearDown
]

{ #category : 'tests' }
SettingsManagerTest >> testDefaultValueIsNotStored [

	self class testValue: 1.

	manager storeSetting: (manager settingNamed: #testValue).

	self assertEmpty: self storedIdentifiers
]

{ #category : 'tests' }
SettingsManagerTest >> testLoadSettingsRestoresStoredValues [

	self class
		testValue: 2;
		otherTestValue: 10.
	manager storeSettings.

	self class testValue: 3.
	manager loadSettings.

	self assert: self class testValue equals: 2
]

{ #category : 'tests' }
SettingsManagerTest >> testNonDefaultValueIsStored [

	self class testValue: 2.

	manager storeSetting: (manager settingNamed: #testValue).

	self
		assertCollection: self storedIdentifiers
		hasSameElements: { (manager settingNamed: #testValue) settingIdentifier }
]

{ #category : 'tests' }
SettingsManagerTest >> testSettingFindsItsParentGroupDeclaredElsewhere [

	| settings grouped |
	settings := (SettingsBuilder forPragmaNamed: #settings_manager_test_groups) settings.
	grouped := settings detect: [ :each | each name = #groupedValue ].

	self assert: grouped parent name equals: #testGroup
]

{ #category : 'tests' }
SettingsManagerTest >> testSettingWithoutItsGroupIsLoadedWithTheOthers [

	| orphan |
	manager := SettingsManager forPragmaNamed: #settings_manager_test_orphans.
	manager settingsFile: FileSystem memory root / 'preferences.ston'.
	orphan := manager settingNamed: #orphanValue.
	self class
		testValue: 2;
		otherTestValue: 20.
	manager storeSettings.

	self class
		testValue: 3;
		otherTestValue: 30.
	manager loadSettings.

	self deny: orphan hasParent.
	self assert: orphan realValue equals: 2.
	self assert: (manager settingNamed: #otherTestValue) realValue equals: 20
]

{ #category : 'tests' }
SettingsManagerTest >> testStoreSettingsSeparatelyKeepsBoth [

	self class
		testValue: 2;
		otherTestValue: 20.

	manager storeSetting: (manager settingNamed: #testValue).
	manager storeSetting: (manager settingNamed: #otherTestValue).

	self
		assertCollection: self storedIdentifiers
		hasSameElements: (#( #testValue #otherTestValue ) collect: [ :each | (manager settingNamed: each) settingIdentifier ])
]

{ #category : 'tests' }
SettingsManagerTest >> testStoringTheDefaultValueRemovesTheStoredValue [

	self class testValue: 2.
	manager storeSetting: (manager settingNamed: #testValue).

	self class testValue: 1.
	manager storeSetting: (manager settingNamed: #testValue).

	self assertEmpty: self storedIdentifiers
]
