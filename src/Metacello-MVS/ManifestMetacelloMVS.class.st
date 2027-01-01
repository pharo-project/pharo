"
I choose the versions of the projects that Metacello loads from their semantic versions, instead of taking the ones written in the baselines. A version in a baseline becomes a minimum.

## Entry points

I add three messages to `Metacello`:
- `mvs`, for the minimal version selection: each project is loaded in the lowest version that meets all the minimums. `minvs` is the same.
- `maxvs`, for the maximal version selection: each project is loaded in its latest release of the same major version.
- `dev:repository:`, to take a project at a branch or a commit, whatever version is asked for it.

`MetacelloMVSResolver` and `MetacelloMaxVSResolver` do the work, and their class comments give the rules. Two major versions of one project are an error.

## Interactions with other packages

*Depends on*: `Metacello-Core`, whose `MetacelloResolver` I subclass.

*Used by*: `Metacello-CommandLine`, for its options `--mvs` and `--maxvs`.

## Design Rationale

A resolution can be recorded and replayed without the network (`MetacelloMVSRecordingRepositorySource` and `MetacelloMVSRecordedRepositorySource`), to test one or to study a problem.
"
Class {
	#name : 'ManifestMetacelloMVS',
	#superclass : 'PackageManifest',
	#category : 'Metacello-MVS-Manifest',
	#package : 'Metacello-MVS',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestMetacelloMVS class >> ruleExcessiveArgumentsRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#MetacelloMVSRecordedRepositorySource #repository:at:class:methods:readFrom:problems: #false)) #'2026-11-10T10:35:09.800145+01:00') )
]
