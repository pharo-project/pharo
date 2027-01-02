"
I hold kinds of slots and class variables ready to use, that do more than keep a value: give it a default, compute it, hold it weakly, or tell when it changes.

```
Object << #MyClass
	slots: { #count => InitializedSlot default: 0 };
	package: 'MyPackage'
```

- `InitializedSlot` and `LazySlot` give a default value, at once or at the first read. `InitializedClassVariable` and `LazyClassVariable` do it for class variables.
- `WeakSlot`, `WeakClassVariable`, `ProcessLocalSlot`, `ComputedSlot` and `HistorySlot` change where the value is or how it is read.
- `ObservableSlot`, used with the trait `TObservable`, runs actions when the value changes.
- `DeprecatedSlot` warns when a deprecated instance variable is used.

## Interactions with other packages

*Depends on*: `Kernel-CodeModel` for `Slot` and `ClassVariable`, `Shift-ClassBuilder`, and `Deprecation` for `DeprecatedSlot`.

*Used by*: `Spec2-Core`, for the observable properties of its presenters, and `DebugPoints`.
"
Class {
	#name : 'ManifestVariablesLibrary',
	#superclass : 'PackageManifest',
	#category : 'VariablesLibrary-Manifest',
	#package : 'VariablesLibrary',
	#tag : 'Manifest'
}
