"
I am a window that lists classes, such as the result of a search. I stay open while the user goes through the classes: activating one opens it in the system browser.

Other tools find me in `Smalltalk tools` under the name `#classList`, and open me with `browseClasses:title:`.

I am temporary: I should go once Pharo has a real tool to browse classes and their references, or once the method browser (`StMethodBrowser`) can show classes too. See https://github.com/pharo-project/pharo/issues/20816
"
Class {
	#name : 'ClyClassListPresenter',
	#superclass : 'SpPresenter',
	#instVars : [
		'classesTable',
		'title'
	],
	#category : 'Calypso-SystemTools-QueryBrowser-UI',
	#package : 'Calypso-SystemTools-QueryBrowser',
	#tag : 'UI'
}

{ #category : 'opening' }
ClyClassListPresenter class >> browseClasses: classes title: aString [

	classes ifEmpty: [ ^ InformativeNotification signal: 'No classes found' ].
	^ (self newApplication: StPharoApplication current)
		  classes: classes;
		  title: aString;
		  open
]

{ #category : 'class initialization' }
ClyClassListPresenter class >> initialize [

	self registerToolsOn: Smalltalk tools
]

{ #category : 'tools registry' }
ClyClassListPresenter class >> registerToolsOn: registry [
	"Add ourselves to registry. See [Smalltalk tools]"

	registry register: self as: #classList
]

{ #category : 'private' }
ClyClassListPresenter >> browseClass: aClass [

	(self application toolNamed: #browser) openOnClass: aClass
]

{ #category : 'accessing' }
ClyClassListPresenter >> classes: classes [

	classesTable items: (classes sorted: [ :a :b | a name <= b name ])
]

{ #category : 'accessing' }
ClyClassListPresenter >> classesTable [

	^ classesTable
]

{ #category : 'initialization' }
ClyClassListPresenter >> connectPresenters [

	classesTable whenActivatedDo: [ :selection | self browseClass: selection selectedItem ]
]

{ #category : 'layout' }
ClyClassListPresenter >> defaultLayout [

	^ SpBoxLayout newTopToBottom
		  add: classesTable;
		  yourself
]

{ #category : 'initialization' }
ClyClassListPresenter >> initializePresenters [

	classesTable := self newTable.
	classesTable
		addColumn: (SpCompositeTableColumn new
				 title: 'Class';
				 addColumn: (SpImageTableColumn new
						  evaluated: [ :class | self iconNamed: class systemIconName ];
						  width: 20;
						  yourself);
				 addColumn: (SpStringTableColumn evaluated: [ :class | class name ]);
				 yourself);
		addColumn: (SpStringTableColumn title: 'Package' evaluated: [ :class | class package name ]);
		beResizable
]

{ #category : 'initialization' }
ClyClassListPresenter >> initializeWindow: aWindowPresenter [

	super initializeWindow: aWindowPresenter.
	aWindowPresenter
		title: title;
		initialExtent: 500 @ 400
]

{ #category : 'accessing' }
ClyClassListPresenter >> title: aString [

	title := aString
]
