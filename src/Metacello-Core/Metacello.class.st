"
# Metacello User Guide

In this guide we'll take a walk through a couple of common development scenarios and highlight some of the features of the *Metacello Scripting API*.

*For more detailed documentation on the Metacello Scripting API, see the [Metacello Scripting API Documentation][1].*

## Introduction

The number one job of the *Metacello Scripting API* is to simplify the
job of loading projects into your image. 

```Smalltalk
Metacello new
	repository: 'github://SeasideSt/Seaside:v3.4.6/repository';
	baseline: 'Seaside3';
	load.
```

## Loading

In this example of the [`load` command][5], `baseline:` names the project, whose **BaselineOfSeaside3** package Metacello reads from the repository, and the [repository description][3] says where that repository is and which version to load: the tag `v3.4.6`, with the code in its `repository` directory.

`load` loads the default group of the baseline. `load:` loads the groups or packages it names instead:

```Smalltalk
Metacello new
	baseline: 'Seaside3';
	repository: 'github://SeasideSt/Seaside:v3.4.6/repository';
	load: #('Core' 'REST').
```

## Listing

Once you've loaded one or more projects into your image, you may want to list them. The following is an example of the [`list` command][6]:

```Smalltalk
Metacello image
	baseline: 'Seaside3';
	list.
```

The `image` message tells Metacello that you'd like to look at only loaded baselines: the script fails when Seaside3 is not loaded.

The `list` command itself returns a list of [MetacelloProjectSpec][7] instances, one for each baseline the script names, that can be printed, inspected or otherwise manipulated.

```Smalltalk
Metacello registry
	baseline: 'Seaside3';
	list.
```

The `registry` message tells Metacello that you'd like to look at all projects in the [registry][8] whether or not they are loaded.

The registrations of all the projects in the [registry][8] are listed by:

```Smalltalk
Metacello registrations.
```

## Getting

Once you've loaded a project into your image the next logical step is upgrading your project to a new version. 

Let's say that a new version of Seaside has been released and that you want to upgrade. This is a two step process: 

* [get the baseline of the new version][11]
* [load the new version][12]

### Get the baseline of the new version

The following expression gets the baseline of Seaside from the repository of its new version:

```Smalltalk
Metacello image
	baseline: 'Seaside3';
	repository: 'github://SeasideSt/Seaside:v3.5.9/repository';
	get.
```

The `get` command loads the baseline package from the repository, not the packages of the project.

The `get` command will update the [registry][8] with the new repository location information.

You may also use the `get` command to load the baseline of a project that is not registered yet, without actually loading the project itself:

```Smalltalk
Metacello new
	baseline: 'Seaside3';
	repository: 'github://SeasideSt/Seaside:v3.5.9/repository';
	get.
```

The project information will be registered in the [registry][8] and marked as *unloaded*.

### Load the new version

Once you've got the baseline of the new version of Seaside into your image, you may upgrade your image with the following expression:

```Smalltalk
Metacello image
	baseline: 'Seaside3';
	load.
```

By using the `image` message, you are asking Metacello to look the project up in the [registry][8] before performing the operation, so it isn't necessary to supply all of the project details for every command operation.

Of course, the `load` command updates the [registry][8].

## Locking

Let's say that your application works only with the version of Seaside you have loaded, and that you want to try out a project that depends on Seaside: loading it would load the version of Seaside it asks for as well.

This is an unfortunate side effect of Metacello trying to *do the right thing*, only in your case it is the wrong thing.

Fortunately, the [`lock` command][9] can give you control. First you need to `lock` the Seaside project:

```Smalltalk
Metacello image
  baseline: 'Seaside3';
  lock.
```

The `image` message tells Metacello to do a lookup in the list of loaded projects and then to put a lock on the loaded version of the project.

After a project is locked, a project trying to load it will just skip it. Notice that you are responsible for any problem product of this lock.

## Unlocking

You can unlock your project by executing:

```Smalltalk
Metacello image
  baseline: 'Seaside3';
  unlock.
```

[1]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloScriptingAPI.md
[3]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloScriptingAPI.md#repository-descriptions
[5]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloScriptingAPI.md#loading
[6]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloScriptingAPI.md#listing
[7]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloScriptingAPI.md#metacelloprojectspec
[8]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloScriptingAPI.md#metacello-project-registry
[9]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloScriptingAPI.md#locking
[11]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloUserGuide.md#get-a-new-version-of-the-configuration
[12]: https://github.com/dalehenrich/metacello-work/blob/master/docs/MetacelloUserGuide.md#load-the-new-version
"
Class {
	#name : 'Metacello',
	#superclass : 'Object',
	#instVars : [
		'scriptExecutor',
		'silently'
	],
	#category : 'Metacello-Core-Model',
	#package : 'Metacello-Core',
	#tag : 'Model'
}

{ #category : 'instance creation' }
Metacello class >> image [

	^ self new
		  scriptExecutorClass: MetacelloScriptImageExecutor;
		  yourself
]

{ #category : 'instance creation' }
Metacello class >> registrations [

	^ MetacelloProjectRegistry registry registrations
]

{ #category : 'instance creation' }
Metacello class >> registry [

	^ self new
		  scriptExecutorClass: MetacelloScriptRegistryExecutor;
		  yourself
]

{ #category : 'private' }
Metacello class >> scriptExecutorClass [

	^ MetacelloScriptApiExecutor
]

{ #category : 'api projectSpec' }
Metacello >> baseline: projectName [

	self scriptExecutor baselineArg: projectName
]

{ #category : 'api projectSpec' }
Metacello >> baseline: aProjectName repository: aRepositoryDescription [
	"Add aProjectName from aRepositoryDescription as a root of the script, loading its default groups (see baseline:repository:loads:)"

	self baseline: aProjectName repository: aRepositoryDescription loads: #(  )
]

{ #category : 'api projectSpec' }
Metacello >> baseline: aProjectName repository: aRepositoryDescription loads: aCollectionOfNames [
	"Add aProjectName from aRepositoryDescription as a root of the script, loading aCollectionOfNames (empty for its default groups), after the root the baseline:, repository: and load: pieces build and the roots added before. A load resolves all its roots together"

	self scriptExecutor addRoot: ((self scriptExecutor specNamed: aProjectName)
			 repository: aRepositoryDescription;
			 loads: aCollectionOfNames asArray;
			 yourself)
]

{ #category : 'api options' }
Metacello >> beStrict [

	self beStrict: true
]

{ #category : 'api options' }
Metacello >> beStrict: aBoolean [

	self scriptExecutor beStrict: aBoolean
]

{ #category : 'api repository shortcuts' }
Metacello >> bitbucketUser: userName project: projectName commitish: commitish path: path [

	self repository: 'bitbucket://' , userName , '/' , projectName , ':' , (commitish ifEmpty: [ 'master' ]) , '/' , path
]

{ #category : 'api projectSpec' }
Metacello >> className: className [

	self scriptExecutor classNameArg: className
]

{ #category : 'private' }
Metacello >> execute: aBlock [
	"Run one command with my executor. A Metacello runs one command and is thrown away. If the execution should be silent, disable Jobs. My executor keeps the resolution, even when the command fails (see resolution)"

	^ silently
		  ifTrue: [
				  Job disableDuring: [
						  aBlock value: self scriptExecutor.
						  self scriptExecutor execute ] ]
		  ifFalse: [
				  aBlock value: self scriptExecutor.
				  self scriptExecutor execute ]
]

{ #category : 'api actions' }
Metacello >> fetch [

	^ self execute: [ :executor | executor fetch: #(  ) ]
]

{ #category : 'api actions' }
Metacello >> fetch: required [

	^ self execute: [ :executor | executor fetch: required ]
]

{ #category : 'api repository shortcuts' }
Metacello >> filetreeDirectory: directoryName [
  self repository: 'filetree://' , directoryName
]

{ #category : 'api repository shortcuts' }
Metacello >> gemsource: projectName [
  self repository: 'http://seaside.gemtalksystems.com/ss/' , projectName
]

{ #category : 'api actions' }
Metacello >> get [
	"resolve project name in given repository and return an instance of MetacelloProject resolved from a BaselineOf"

	^ self execute: [ :executor | executor get ]
]

{ #category : 'api repository shortcuts' }
Metacello >> githubUser: userName project: projectName commitish: commitish path: path [

	self repository: 'github://' , userName , '/' , projectName , ':' , (commitish ifEmpty: [ 'master' ]) , '/' , path
]

{ #category : 'api options' }
Metacello >> ignoreImage [
	"ignore image state"

	self scriptExecutor ignoreImage: true
]

{ #category : 'initialization' }
Metacello >> initialize [

	super initialize.
	silently := Smalltalk isInteractive not "Load silently in non interactive mode by default"
]

{ #category : 'api actions' }
Metacello >> list [
	"list projects in registry"

	^ self execute: [ :executor | executor list ]
]

{ #category : 'api actions' }
Metacello >> load [

	^ self execute: [ :executor | executor load: #(  ) ]
]

{ #category : 'api actions' }
Metacello >> load: required [

	^ self execute: [ :executor | executor load: required ]
]

{ #category : 'api options' }
Metacello >> loader: aLoader [

	self scriptExecutor loader: aLoader
]

{ #category : 'api actions' }
Metacello >> lock [
	"lock projects in registry"

	^ self execute: [ :executor | executor lock ]
]

{ #category : 'api actions' }
Metacello >> locked [
  "list of locked projects in registry"

  ^ self
    project: [ :projectSpec | projectSpec isLocked ];
    list
]

{ #category : 'api options' }
Metacello >> onConflict: aBlock [

	self scriptExecutor onConflict: aBlock
]

{ #category : 'api options' }
Metacello >> onConflictUseIncoming [
  self onConflict: [ :ex :loaded :incoming | ex useIncoming ]
]

{ #category : 'api options' }
Metacello >> onConflictUseIncoming: incomingProjects useLoaded: loadedProjects [
  self
    onConflict: [ :ex :loaded :incoming | 
      (incomingProjects includes: incoming baseName)
        ifTrue: [ ex useIncoming ]
        ifFalse: [ 
          (loadedProjects includes: incoming baseName)
            ifTrue: [ ex useLoaded ] ].
      ex pass ]
]

{ #category : 'api options' }
Metacello >> onConflictUseLoaded [
  self onConflict: [ :ex :loaded :incoming | ex useLoaded ]
]

{ #category : 'api options' }
Metacello >> onDowngrade: aBlock [

	self scriptExecutor onDowngrade: aBlock
]

{ #category : 'api options' }
Metacello >> onDowngradeUseIncoming [
  self onDowngrade: [ :ex :loaded :incoming | ex useIncoming ]
]

{ #category : 'api options' }
Metacello >> onDowngradeUseIncoming: projectNames [

	self onDowngrade: [ :ex :loaded :incoming |
			(projectNames includes: loaded baseName)
				ifTrue: [ ex useIncoming ]
				ifFalse: [ ex useLoaded ] ]
]

{ #category : 'api options' }
Metacello >> onLock: aBlock [

	self scriptExecutor onLock: aBlock
]

{ #category : 'api options' }
Metacello >> onLockBreak [
  self onLock: [ :ex :loaded :incoming | ex break ]
]

{ #category : 'api options' }
Metacello >> onLockBreak: projectNames [
  self
    onLock: [ :ex :loaded :incoming | 
      (projectNames includes: loaded baseName)
        ifTrue: [ ex break ]
        ifFalse: [ ex honor ] ]
]

{ #category : 'api options' }
Metacello >> onUpgrade: aBlock [

	self scriptExecutor onUpgrade: aBlock
]

{ #category : 'api options' }
Metacello >> onUpgradeUseLoaded [
  self onUpgrade: [ :ex :loaded :incoming | ex useLoaded ]
]

{ #category : 'api options' }
Metacello >> onUpgradeUseLoaded: projectNames [
  self
    onUpgrade: [ :ex :loaded :incoming | 
      (projectNames includes: loaded baseName)
        ifTrue: [ ex useLoaded ]
        ifFalse: [ ex useIncoming ] ]
]

{ #category : 'api options' }
Metacello >> onWarning: aBlock [

	self scriptExecutor onWarning: aBlock
]

{ #category : 'api options' }
Metacello >> onWarningLog [
  self
    onWarning: [ :ex | 
      MetacelloNotification signal: ex description.
      ex resume ]
]

{ #category : 'api actions' }
Metacello >> record [

	^ self execute: [ :executor | executor record: #(  ) ]
]

{ #category : 'api actions' }
Metacello >> record: required [

	^ self execute: [ :executor | executor record: required ]
]

{ #category : 'api actions' }
Metacello >> register [
	"change registered project"

	^ self execute: [ :executor | executor register ]
]

{ #category : 'api projectSpec' }
Metacello >> repository: repositoryDescription [

	self scriptExecutor repositoryArg: repositoryDescription
]

{ #category : 'api actions' }
Metacello >> resolution [
	"The MetacelloResolution of my command (load, resolve...), errors and warnings included, also after a load failed; nil before it resolved. For example:
		Metacello new baseline: 'Foo'; repository: '...'; load; resolution"

	^ self scriptExecutor resolution
]

{ #category : 'api actions' }
Metacello >> resolve [
	"Answer the MetacelloResolution of a load of the default groups: every project it would load, at the version chosen, and the errors and warnings found. Loads and registers nothing"

	^ self execute: [ :executor | executor resolve: #(  ) ]
]

{ #category : 'api actions' }
Metacello >> resolve: required [
	"Answer the MetacelloResolution of a load of required: every project it would load, at the version chosen, and the errors and warnings found. Loads and registers nothing"

	^ self execute: [ :executor | executor resolve: required ]
]

{ #category : 'api options' }
Metacello >> resolver: aMetacelloResolver [
	"Choose the versions to load with aMetacelloResolver instead of Metacello's default, which asks the handlers or the user at each conflict (MetacelloInteractiveResolver)"

	self scriptExecutor resolver: aMetacelloResolver
]

{ #category : 'accessing' }
Metacello >> scriptExecutor [

	^ scriptExecutor ifNil: [ scriptExecutor := MetacelloScriptApiExecutor new ]
]

{ #category : 'accessing' }
Metacello >> scriptExecutorClass: anObject [

	scriptExecutor ifNotNil: [ self error: 'The script executor class should be the first thing to parametrize and only once..' ].

	scriptExecutor := anObject new
]

{ #category : 'api options' }
Metacello >> silently [
	"no progress bars"

	silently := true
]

{ #category : 'api repository shortcuts' }
Metacello >> smalltalkhubUser: userName project: projectName [

	self repository: 'http://smalltalkhub.com/mc/' , userName , '/' , projectName , '/main'
]

{ #category : 'api repository shortcuts' }
Metacello >> squeaksource3: projectName [
  self repository: 'http://ss3.gemtalksystems.com/ss/' , projectName
]

{ #category : 'api repository shortcuts' }
Metacello >> squeaksource: projectName [
    self repository: 'http://www.squeaksource.com/' , projectName
]

{ #category : 'api repository shortcuts' }
Metacello >> ss3: projectName [
    self squeaksource3: projectName
]

{ #category : 'api actions' }
Metacello >> unlock [
	"unlock projects in registry"

	^ self execute: [ :executor | executor unlock ]
]

{ #category : 'api actions' }
Metacello >> unregister [
	"unlock projects in registry"

	^ self execute: [ :executor | executor unregister ]
]
