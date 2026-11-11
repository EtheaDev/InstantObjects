# InstantObjects — bug review (November 2026)

**What was done:**
- Seven agents read in parallel about 75,000 lines of the run-time code. Design-time forms were excluded.
- The bugs marked **[V]** were checked again by hand in the code. The others come from the agents' reports, which re-read them in context; they were not compiled or tested at that stage.
- Every bug in the "Fix status" tables below has been fixed with this method: first a test that fails with the original code, then the fix, then the test passing.

**Column legend (sections 1-4):**
- G = severity: H (high), M (medium), L (low).
- The *Fix* column only names the change to make; details are in the *Problem* column.

---

## Fix status (updated 2026-11-11, release 4.4.0)

**Result:** the suite `Tests/TestIO_DUnit_D13` passes on both Win32 and Win64: 503 tests passed, 1 ignored (the known leak described below), no leaks reported. Before the review there were 417 tests.

| Report # | Bug | Fixed file | Test |
|---|---|---|---|
| 14 | `ConversionError(nil)`: access violation | InstantPersistence.pas | TestInstantBoolean / TestInstantString |
| 30 | `Reset` of Float and Currency did not clear the value | InstantPersistence.pas | TestInstantFloat / TestInstantCurrency (TestReset updated) |
| 8 | `TInstantObjectStores.SetItems`: stack overflow | InstantPersistence.pas | TestInstantObjectStore.TestSetItems |
| 12 | `TInstantOwnedCollection.Assign` also copied the owner | InstantClasses.pas | TestInstantClassMetadata.TestAssignKeepsAttributeOwner |
| 17 | IQL constant `[` without `]`: infinite loop | InstantCommand.pas | TestInstantCommand (new) |
| 57 | `InstantReadObject` ignored `Stream.Position` | InstantClasses.pas | TestInstantClasses.TestInstantReadObjectXMLFromPosition |
| 52 | `A..Z` ranges in `ValidChars` did not work | InstantPresentation.pas | TestInstantExposer.TestValidCharsRange |
| 5 | Failed commit: no rollback and changes lost | InstantPersistence.pas | TestMockConnector.TestCommitFailure* |
| 11 | `RecNoOfObject` off by one in the sequenced branch | InstantBrokers.pas | TestInstantNavigationalQuery (new) |
| 9, 10 | `InitObjectReferences`: double free and truncated DateTime key | InstantBrokers.pas | TestInstantSQLQuery (new) |
| 7 | `RefreshAll`: changed the cache while enumerating it, and the progress reached 125% | InstantPersistence.pas | TestInstantRefreshAll (new) |
| 22 | `TInstantPump`: leak of every copied object | InstantPump.pas | TestInstantPump (new) |
| 25, 32 | `Reference`/`References.Assign` between different connectors: exception and leak | InstantPersistence.pas | TestInstantCrossConnectorAssign (new) |
| 6 | A new object was still persistent after a rollback | InstantPersistence.pas | TestMockConnector.TestRollbackNewObject |
| 34 | After the rollback of a Dispose the object was not put back in the cache | InstantPersistence.pas | TestMockConnector.TestRollbackDispose |
| 31 | `TInstantReference.GetIsDefault` raised an exception on an empty reference | InstantPersistence.pas | TestInstantReference.TestIsDefaultEmptyWithDefaultValue |
| 36 | `TInstantBoolean.SetAsInteger(2)` produced a non-canonical Boolean | InstantPersistence.pas | TestInstantBoolean.TestAsIntegerNonCanonical |
| 15 | `TInstantObjectReference.Assign`: lost class and Id and shared `FObjectData` | InstantPersistence.pas | TestInstantObjectReference.TestAssign* |
| 45 | `OnCommandExecuteError` was never called | InstantDBBuild.pas | TestInstantDBBuild (new) |
| 53 | `InstantCompareValues` with Boolean and UString | InstantUtils.pas | TestInstantUtils (new) |
| 16 | Blob with UseUnicode: read and write were not symmetric | InstantPersistence.pas | TestInstantBlob.Test*Unicode |
| 13 | Exposer: long Unicode strings were truncated in the middle of a character | InstantPresentation.pas | TestInstantExposer.TestLongStringTruncation |
| 50 | IQL: `NOT` did not accept `EXISTS(...)`, `:param` and functions | InstantCommand.pas | TestInstantCommand.TestNotExists / TestNotParamAndFunction |
| 51 | IQL: `A + -1` was read as a `+-` operator | InstantCommand.pas | TestInstantCommand.TestUnaryMinusAfterAddOp (+ TestCompoundRelOps) |
| 15 (low) | IQL: an unterminated string raised no error and lost its last character | InstantTextFiler.pas, InstantConsts.pas | TestInstantCommand.TestUnterminatedString |
| 16 (low) | IQL: `InternalClear` did not reset `Distinct` and some children of subqueries | InstantCommand.pas | TestInstantCommand.TestReassignTextClearsDistinct |
| 59 | InstantCode: common options (`required`, `index`, `label`...) were lost on Reference, References, Part and Parts | InstantCode.pas | TestInstantCode.TestReferenceOptionsRead |
| 60 | InstantCode: quotes in metadata values were not doubled when writing nor restored when reading | InstantCode.pas | TestInstantCode.TestQuotedLabelRead / TestQuotedLabelWrite |
| 61 | InstantCode: a `//` comment in files with LF-only line breaks made the rest of the file ignored | InstantCode.pas | TestInstantCode.TestLineCommentWithLF |
| 62 | InstantCode: `{ IOMETADATA` with a space was recognized but then not read | InstantCode.pas | TestInstantCode.TestMetadataTagWithSpace |
| 46 | DBEvolution: new tables were created without secondary indexes | InstantDBEvolution.pas | TestInstantDBEvolution.TestNewTableIndexes (new) |
| 47 | DBEvolution: indexes were dropped after the ALTER of the field | InstantDBEvolution.pas | TestInstantDBEvolution.TestDropIndexBeforeAlterField |
| 29 | Generic ALTER: a temporary field added to the scheme at every statement | InstantDBBuild.pas | TestInstantDBBuild.TestNoTempFieldLeftInScheme |
| 21 | Generic ALTER: the rollback dropped the temporary field also when it held the only copy of the data | InstantDBBuild.pas | TestInstantDBBuild.TestFailureAfterDropKeepsTempField / TestFailureAtFirstStep |
| 56 | Exposer: `Locate`/`LocateObject`/`SetRecNo` without `CheckBrowseMode` | InstantPresentation.pas | TestInstantSelector.TestLocateWhileEditing |
| 55 (+ new) | Exposer: dates read as 8 bytes instead of 4; also `IsNull` on Date/Time/DateTime never worked | InstantPresentation.pas | TestInstantExposer.TestEmptyDateAndTimeFields |
| 12 (low) | Exposer: `InsertObject` on an empty dataset was ignored | InstantPresentation.pas | TestInstantExposer.TestInsertObjectIntoEmpty |
| 11 (low) | Exposer: `FNewObject` was never cleared (after an Insert `Options` could not be changed anymore) | InstantPresentation.pas | TestInstantExposer.TestOptionsAfterInsert |
| 54 | Exposer: `Revert` after Edit, Edit and Delete used an object already freed | InstantPresentation.pas | TestInstantSelector.TestRevertEditsAndDelete |
| 14 (low) | Exposer: `OnIncludeField` received names with `..` | InstantPresentation.pas | TestInstantExposer.TestIncludeFieldNames |
| 20 (low) | Exposer: with a blob stream in `bmReadWrite`, `Cancel` did not undo the change | InstantPresentation.pas | TestInstantExposer.TestCancelBlobReadWrite |
| 73 | XML/JSON: `Dispose` used the current Id instead of `PersistentId` and ignored the result of the file deletion | InstantXML.pas, InstantJSON.pas, InstantConsts.pas | TestXMLBroker.TestDisposeAfterIdChange / TestDisposeLockedFile (JSON: only compiled with Neon enabled) |
| 26 | External Parts: `Items[i] := Obj` left an extra reference (leak) and did not set the owner | InstantPersistence.pas | TestInstantParts.TestTInstantExtParts.TestSetItems |
| 33 | `ForEachAttribute` and `StoreAllInstantObjects`: infinite recursion with circular references | InstantPersistence.pas | TestInstantForEachAttribute (new) |
| new | `ForEachAttribute` ignored inherited attributes (`StoreAllInstantObjects` on a subclass skipped the containers of the base class) | InstantPersistence.pas | TestInstantForEachAttribute.TestForEachAttributeInherited |
| (part 2) 11 | `TInstantCache.Remove` removed the cached instance when destroying another instance with the same Id | InstantPersistence.pas | TestMockConnector.TestCacheRemoveOtherInstance |
| (part 1) 11 | `Dereference` ignored `Retry` and read broken references again every time | InstantPersistence.pas | TestInstantRefreshAll.TestDereferenceBrokenNoRetry |
| (part 1) 10 | `TInstantBlob.WriteBuffer` cleared `IsChanged` when writing equal data | InstantPersistence.pas | TestInstantBlob.TestWriteBufferKeepsChanged |
| (part 1) 9 | `InstantFindAttribute` returned the intermediate attribute for a path with a missing object | InstantPersistence.pas | TestInstantUtils.TestFindAttributePath |
| (part 2) 10 | External Parts: access violation on a part whose object does not exist anymore | InstantPersistence.pas | TestInstantRefreshAll.TestMissingExternalPart |
| (part 2) 12 | `References.IndexOfInstance` found a not loaded reference with the same class and Id | InstantPersistence.pas | TestInstantReferences.TestIndexOfInstanceNotLoaded |
| (part 2) 9 | `Retrieve` with `ARefresh`: a refresh error on a cached object caused "Invalid pointer operation" (double free) and hid the error | InstantPersistence.pas | TestInstantRefreshAll.TestRetrieveCachedRefreshError |
| (part 1) 12 | `TInstantObjectReference.ReadObject` did not free `FObjectData` | InstantPersistence.pas | TestInstantObjectReference.TestReadObjectFreesObjectData |
| 17 (low) | `TInstantAttributeMetadata.Assign` did not recreate the validator | InstantMetadata.pas | TestInstantAttributeMetadata.TestAssignResetsValidator |
| 16 (low) | ValidChars `aBa..z`: `B` became invalid | InstantStandardValidators.pas | TestInstantAttributeMetadata.TestValidCharsRangeStartRepeated |
| 9 (Utils) | `InstantConstArrayToVariant`: Int64, Unicode strings and WideChar not handled (`vtAnsiString` was also wrong) | InstantUtils.pas | TestInstantUtils.TestConstArrayToVariant |
| 15 (low) | TextFiler: `ReadMatching` failed at the end of the text; `ReadNext` did not find `ab` in `aab` | InstantTextFiler.pas | TestInstantUtils.TestTextReader* |
| 72 | XML/JSON: storing a new object (or changing the Id of a stored object) with the Id of another stored object overwrote its file without errors. Now it raises `EInstantKeyViolation`, as the SQL brokers do. The fixtures that share the `XMLTestData` folder (TestFullModel, TestInstantExposer, TestInstantSelector) now start from an empty folder (`ClearXMLTestData`) instead of storing again the same objects | InstantXML.pas, InstantJSON.pas | TestXMLBroker.TestInsertDuplicateIdRaises / TestChangeIdToExistingRaises (JSON: only compiled with Neon enabled) |

**Bugs reported by the review but not reproduced (code not changed):**
- `TInstantReference.LoadObjectFromStream`: the object read from the stream is not persistent, so `SameInstance` is false and the reference count stays balanced.
- `InternalAddReference` hiding exceptions: latent, because `ReferenceObject` with a class and an Id cannot raise exceptions.

### FireDAC + MS SQL Server integration tests

**Project:** `Tests/TestIO_FireDAC_MSSQL_D13` (DUnitX console, Win32 and Win64), unit `Tests/TestFireDACMSSQL.pas`.
- It uses a real SQL Server database with Windows authentication. The default is `localhost\SQLEXPRESS01` / `IO_TEST`; the environment variables `IO_TEST_MSSQL_SERVER` and `IO_TEST_MSSQL_DATABASE` change them.
- **The database is rebuilt by the tests at every run (BuildDatabase).**
- All tests run twice: without and with `UseDelimitedIdents`.
- Result: 20 tests out of 20, on both Win32 and Win64.

| Report # | Bug | Fixed file | Test |
|---|---|---|---|
| 49 | FireDAC catalog: on MSSQL the `DATETIME` columns of Date and Time attributes caused an ALTER at every evolve. `dtSingle`/`dtExtended` and the Boolean alternative for `dtInt16` were also missing | InstantFireDACCatalog.pas | TestEvolveAfterBuildHasNoCommands |
| 42 | SQL resolver: after changing the Id of an object, its external links were left orphaned. Links were deleted and searched with `Id` instead of `PersistentId`, and were not rewritten when only the Id changed. Same fix for reading external parts | InstantBrokers.pas | TestExternalLinksAfterIdChange |
| 37 | Statement cache: a nested call with the same statement closed the dataset still in use ("closed dataset" when removing a sub project). The check on a nil `AParams` was also fixed | InstantBrokers.pas | TestStatementCacheNestedParts |
| — | Check on MSSQL of the IQL parser fixes (`NOT EXISTS`, unary minus) and of paths with joins | — | TestQueries |
| 38 | Virtual containers with `UseDelimitedIdents`: the generated SQL contained `[TABLE.FIELD]` ("invalid column name"). FROM and ORDER BY were delimited also when customized; `CLASS` and `ID` were written without delimiters | InstantBrokers.pas | TestVirtualContainerRead / TestVirtualContainerAfterDelete (fixture with delimiters) |
| new | Database evolution with FireDAC on MSSQL: the ALTER COLUMN used the PostgreSQL syntax (`ALTER COLUMN x TYPE ...`), so the type of a column could never be changed. New `TInstantFireDACMSSQLGenerator` with the MS SQL Server syntax (as the ADO and DBX brokers already had) | InstantFireDAC.pas | TestEvolveDateTimeColumnToTimeStamp |

**Test model for virtual containers:** `Tests/VirtualModel.pas` (`TVInvoice.Lines: References(TVInvoiceLine) virtual 'VINVOICELINES;InvoiceClass;InvoiceId'`).
- The metadata are read at run time from the `IOMETADATA` comments of the unit, with `TInstantCodeModel`. For this reason `VirtualModel.pas` must be next to the test executable (folder `Tests`).
- `TVInvoice` overrides `GetDetailsStatementValues` to sort the lines by product descending, so the custom order is covered too.

**Closed without changes:** #39 (virtual container with `AutoGenerateStdFields = False`, i.e. with primary keys instead of the standard fields) is not verified: this combination is not used, so it is not a priority.

### "Invalid pointer operation" crash when closing PrimerCross (reported by a user)

**Scenario:** XML broker, 100 random contacts, closing the application.

**Cause (library):**
- A person ↔ company cycle (`Employer` / `Employees`) is broken by `TPerson.FreeInstance` of the demo with `_Employer.Value := nil`.
- Destroying the company releases the person, which is destroyed while its own `SetValue` is still running.
- `TInstantObjectReference.DestroyInstance` cleared `FInstance` only after freeing the instance. The reference of the person, reached again during the destruction, freed the company a second time: double destruction of the `Employees` list.

**Fix (InstantPersistence.pas):**
- `DestroyInstance` clears the reference before releasing the instance.
- `TInstantReference.SetValue` keeps the owner of the attribute alive (`AddRef`/`Free`) until the assignment is completed.

**Test:** `TestInstantCircularReferences.TestBreakOrphanCycleByReference` reproduces exactly the `EInvalidPointer`.

**Known problem, NOT fixed (leak):**
- With a company that has more employees, closing the query leaves in memory the company and part of the employees. `FreeCircularReferences` breaks the cycle only for the object being released, not for the whole group of objects that only reference each other.
- This is the reason of the workaround in `TPerson.FreeInstance` of the demo. That code, however, reads `RefCount` and `_Employer` after `inherited`, when the object may already have been freed.
- Test: `TestQueryWithEmployeesReleasesAll`, marked `[Ignore]`. The problem is solved in a different way in InstantSolutions Framework.

**Changes to the test projects:**
- `TestIO_DUnit_D13.dpr` was named `TestIO_DUnit_D12`: the name was fixed and the `.mdr` file added.
- The new test units were added only to the D13 project.
- `TestInstantCode.TestRenameModelClass` reads `TestModel.pas` with encoding detection (`TStringList.LoadFromFile`), since all the sources are now UTF-8 with BOM.

**Postponed:**
- **Neon serializers (1-3):** `DELPHI_NEON` is disabled, so they cannot be compiled or tested.
- **Other brokers (ADO, DBX, IBX, REST servers):** the priority is FireDAC on MS SQL Server; the other items of sections 1-4 will be fixed on request of the users.

### Related work in release 4.4.0

The bug review was followed by other changes released in 4.4.0 (see the release notes in `README.md`):
- New attribute type **TimeStamp** (`TInstantTimeStamp`, data type `dtTimeStamp`). With the FireDAC broker on MS SQL Server, TimeStamp attributes are stored in `DATETIME2(7)` columns and DateTime attributes in `DATETIME2(3)` columns; DATETIME2 is used only with the FireDAC broker. The FireDAC catalog reads the precision of the date/time columns (`COLUMN_SCALE`), so a `DATETIME` column of a TimeStamp attribute is evolved to `DATETIME2(7)`, while existing `DATETIME` columns of DateTime attributes are kept. Tests: `TestInstantTimeStamp`, `TestXMLBroker.TestTimeStampStoreAndRetrieve`, `TestInstantCode.TestTimeStampAttribute*`, `TestFireDACMSSQL.TestDateTimeColumnTypes` / `TestTimeStampStoreAndRetrieve` / `TestEvolveDateTimeColumnToTimeStamp`.
- **Tools\MdrGen\InstantMdrGen**: command-line generator of the model resource (`.mdr`), the same that the Model Expert writes when a project is compiled in the IDE. It is needed to build a project outside the IDE after changing the model; it produces resources identical byte by byte to the ones of the IDE.

## 1. To be fixed first (data loss, crashes, memory corruption)

| # | File:line | Problem | Fix |
|---|---|---|---|
| 1 [V] | Core/Instant.Neon.Serializers.pas:565 | `TInstantPartsSerializer.Deserialize` does nothing. With the JSON broker or a REST PUT the Parts are not read back, and they are lost at the next store. | Read the array: for each element create it, call ReadDataMember and Add. |
| 2 [V] | Core/Instant.Neon.Serializers.pas:541 | `TInstantReferencesSerializer.Deserialize` calls `Dispose` on the referenced objects that are not in the JSON, deleting them from the database. | Remove `LInstantObject.Dispose`. |
| 3 [V] | Core/Instant.Neon.Serializers.pas:236 | `JSONToPersistentObject` frees the object received from the caller when the JSON cannot be read. The JSON broker then uses it after it has been freed. | Raise an exception and do not free the caller's object. |
| 4 [V] | Brokers/FireDAC/InstantFireDAC.pas:1477 | The emulated ALTER on SQLite computes the rollback condition off by one. If the CREATE of the new table fails after the DROP of the original one, the table is lost. | `InTransaction := (iStatement >= 2) and (iStatement <= 3)` |
| 5 [V] | Core/InstantPersistence.pas:9280 | `CommitTransaction` decrements the level before the commit. If the commit fails, the rollback is never executed: the FireDAC transaction stays open and the objects look "not changed". | Decrement the level after the commit. If the commit fails, call InternalRollback and RestoreTransactedObjectStates. |
| 6 | Core/InstantPersistence.pas:7363 | `SaveState` exits immediately for new objects. After a rollback they stay "persistent" in the cache and the next `Store` does nothing. | Save the state of new objects too when in a transaction. |
| 7 [V] | Core/InstantPersistence.pas:7202 | `RefreshAll` changes the cache while enumerating it: an object deleted from the DB leads to use-after-free. The Progress percentage is wrong too. | Copy the objects to a temporary list before iterating. |
| 8 [V] | Core/InstantPersistence.pas:8210 | `TInstantObjectStores.SetItems` calls itself recursively and overflows the stack. | `inherited Items[Index] := Value` |
| 9 [V] | Core/InstantBrokers.pas:6797 | `InitObjectReferences`: on errors `LObjRef.Free` frees an item still in the TObjectList, causing a double free. | Remove the item from the list instead of calling Free. |
| 10 [V] | Core/InstantBrokers.pas:6732 | A DateTime primary key is converted with `InstantDateToStr`, which loses the time. The Retrieve fails or creates duplicate instances. | Use `InstantDateTimeToStr` for ftDateTime and ftTimeStamp. |
| 11 [V] | Core/InstantBrokers.pas:6602 | `RecNoOfObject` is off by one in the sequenced branch. With XML and JSON `RemoveObject` removes the wrong row. | Return `DataSet.RecNo`. |
| 12 [V] | Core/InstantClasses.pas:905 | `TInstantOwnedCollection.Assign` also copies `FOwner`. After `MergeFromResFile` the metadata point to a model already freed. | Remove the assignment of FOwner. |
| 13 | Core/InstantPresentation.pas:3861 | `LoadFieldValue` with ftWideString truncates to an odd number of bytes and does not write the terminator. Long fields are corrupted on Post. | `Len := FieldDataSize - SizeOf(Char)` and a bounded `StrLCopy`. |
| 14 [V] | Core/InstantPersistence.pas:2588 | `ConversionError(nil)` causes an AV with `BoolAttr.AsString := 'yes'` and with `StrAttr.AsBoolean`. | Check `Assigned(E)`. |
| 15 | Core/InstantPersistence.pas:2270 | `TInstantObjectReference.Assign` clears class and Id when the source is not loaded. It also shares `FObjectData`, which is then freed twice. | Assign the instance first, then class and Id. Do not copy the pointer. |
| 16 | Core/InstantPersistence.pas:3837 / 3952 | Blob: `SetValue` writes ANSI but `GetValue` reads UTF-16. With an odd size there is an AV or an overrun. | Make read and write symmetric and round the size. |
| 17 [V] | Core/InstantCommand.pas:1190 | An IQL constant `[abc` without the closing `]` puts the parser in an infinite loop that consumes memory. | Exit with an error if `Token = ''`. |
| 18 | Brokers/ADO/InstantADO.pas:1239 | `SetDatasetParentRange` is empty. With navigational ADO the external links are not filtered by parent: links and children of other objects are deleted. | Restore the filter or SetRange. |
| 19 [V] | MARSServer/InstantObjects.Neon.MessageBodyReaders.pas:152 | `LJSonValue.Free` frees a child of `LJSONObject`, which is then freed again. The double free happens when the class is not valid or the object is nil. | Free only the value returned by ParseJSONValue. |
| 20 | MARSServer/InstantObjects.Neon.MessageBodyReaders.pas:129 | The UTF-8 body is decoded with `TEncoding.ANSI`: accented letters are corrupted. | `TEncoding.UTF8` |
| 21 | Core/InstantDBBuild.pas:1106 | The rollback of the 6-step generic ALTER always drops the temporary field. After step 2 that field holds the only copy of the data. | Track the step and drop only at steps 1 and 2. |

## 2. Memory leaks

| # | File:line | Problem | Fix |
|---|---|---|---|
| 22 [V] | Core/InstantPump.pas:240 | The object created with `Clone` is never freed: one leak for every copied object. | `try Store finally Free` |
| 23 [V] | MARSServer/…Resources.Base.pas:427 (and WiRL:421) | Every DELETE leaves the retrieved object in memory. | Call `Free` after `Dispose`. |
| 24 | WiRLServer/…Resources.Base.pas:577,606,633 | Every list, keys or count GET leaves the `TInstantQueryBuilder` and the open query in memory. MARS gives it to the context instead. | Free the builder or bind it to the request life cycle. |
| 25 | Core/InstantPersistence.pas:5476 | `TInstantReferences.Assign` between different connectors creates a clone that is never released. | Call `Obj.Free` after `Add`. |
| 26 | Core/InstantPersistence.pas:5387 | `TInstantParts.InternalSetItems` with external storage has an extra AddRef. | `AValue.Free`, as in InternalAdd. |
| 27 | Core/InstantPersistence.pas:2472 | `ReadObject` sets `FObjectData := nil` without freeing it. | `FreeAndNil` |
| 28 | WiRLServer/InstantObjects.Neon.MessageBodyProvider.pas:82 | The JSON root is not freed at every POST or PUT. | |
| 29 | Core/InstantDBBuild.pas:1087 | Every call adds a temporary field to the target scheme. | Create it only once. |

## 3. Wrong behavior (medium)

| # | File:line | Problem |
|---|---|---|
| 30 [V] | Core/InstantPersistence.pas:3103 / 3239 | `Initialize` of Float and Currency has no `else FValue := 0`, so `Reset` does not clear the value. |
| 31 | Core/InstantPersistence.pas:4557 | `TInstantReference.GetIsDefault` raises an exception on an empty reference with a DefaultValue. Streaming with XML and navigational brokers fails. |
| 32 | Core/InstantPersistence.pas:4492 | `TInstantReference.Assign` compares `FConnector` (almost always nil): the Pump fails on References. |
| 33 | Core/InstantPersistence.pas:1766 / 6679 | `StoreAllInstantObjects` and `ForEachAttribute` recurse infinitely with circular references. |
| 34 | Core/InstantPersistence.pas:7247 | `RestoreState` after a cancelled Dispose does not put the object back in the cache. |
| 35 | Core/InstantPersistence.pas:7290 | Retrieve with ARefresh: an exception in Refresh inside the constructor leads to using an instance already freed. |
| 36 | Core/InstantPersistence.pas:3424 | `TInstantBoolean.SetAsInteger(2)` produces a non-canonical Boolean. Fix: `Value := AValue <> 0`. |
| 37 | Core/InstantBrokers.pas:1709 | The statement cache closes a dataset still in use in nested calls (only with StatementCacheCapacity other than 0). |
| 38 | Core/InstantBrokers.pas:5628 | Virtual containers with delimiters: the delimiters are applied to the `%s` placeholder and produce invalid SQL. |
| 39 | Core/InstantBrokers.pas:4858 | A virtual container with AutoGenerateStdFields=False never works. |
| 40 | Core/InstantBrokers.pas:3068 | The navigational resolver does not handle skVirtual References when writing: "Field not found" error. |
| 41 | Core/InstantBrokers.pas:4679 | `except Cancel; end;` hides the Post errors of the links. |
| 42 | Core/InstantBrokers.pas:4769,4788,4924 | Link operations use `Id` instead of `PersistentId`: if the Id changes, orphan links are left. |
| 43 | Core/InstantBrokers.pas:1604 / 6781 | Rebuilding a composite Id is fragile: separator, empty components, possible range error. |
| 44 | Core/InstantBrokers.pas:7413 | `MakePathJoins` with primary keys on multi-level paths generates a JOIN without ON. |
| 45 [V] | Core/InstantDBBuild.pas:740 | `DoCommandExecuteError` is empty: the OnCommandExecuteError event is never called. |
| 46 | Core/InstantDBEvolution.pas:201 | New tables are created without secondary indexes and UNIQUE constraints. |
| 47 | Core/InstantDBEvolution.pas:137 | AlterField commands are executed before dropping the indexes, and on MSSQL the ALTER COLUMN fails. |
| 48 | Catalogs/IBFb:156, MySQL:147 | "Skipped" columns stay in the metadata as dtInteger, and the evolver can generate their DROP. |
| 49 | Brokers/FireDAC/InstantFireDACCatalog.pas:299 | Mappings for dtSingle, alternative Date/Time and Boolean on Int16 are missing: spurious ALTERs or "Duplicate column". |
| 50 | Core/InstantCommand.pas:1042 | `NOT EXISTS(...)`, `NOT :param` and `NOT f(x)` are not accepted by the parser. |
| 51 | Core/InstantCommand.pas:890 | `A + -1` does not work: the operators are joined in a single token. |
| 52 [V] | Core/InstantPresentation.pas:3766 | `A..Z` ranges in ValidChars are never recognized (`Dots` is a WideChar compared with an AnsiString). |
| 53 | Core/InstantUtils.pas:273 | `InstantCompareValues` returns 0 for Boolean and varUString: `Locate` on Boolean fields always finds the first record. |
| 54 | Core/InstantPresentation.pas:1765 / 3662 | Several record buffers for the same object: `Revert` after Edit, Edit and Delete leads to use-after-free. |
| 55 | Core/InstantPresentation.pas:2955 | `GetFieldData` reads 8 bytes for ftDate and ftTime, where DataSize is 4. |
| 56 | Core/InstantPresentation.pas:3997 / 4572 | Locate and SetRecNo do not call `CheckBrowseMode`: the Post stores the wrong object. |
| 57 [V] | Core/InstantClasses.pas:522 / 544 | `InstantReadObject` with XML and JSON uses `Stream.Size` and ignores `Position`. |
| 58 | Core/InstantMetadata.pas:707 | `ReadTagName` is inside an `Assert`: with assertions disabled, loading an XML model breaks. |
| 59 | Core/InstantCode.pas:9220 / 9141 / 1862 | `required`, `index` and the other common options on Reference, Part, Parts and References are lost when reading again. The Model Explorer deletes them from the source. Example: `Model.pas:66` of PrimerCross. |
| 60 | Core/InstantCode.pas:4224 / 7076 | Quotes in metadata (label, default) are not doubled: `Customer's` breaks the parsing of the whole unit. |
| 61 | Core/InstantCode.pas:6932 | A `//` comment is closed only by #13: in files with LF-only line breaks the rest of the file is ignored. |
| 62 | Core/InstantCode.pas:4760 | `AtInstance` and `InternalRead` of IOMETADATA are not consistent: `{ IOMETADATA` makes the parsing fail. |
| 63 | MARSServer/…Resources.pas:89 | `ACheckIfExists` without an attribute is always False: a POST overwrites existing objects. |
| 64 | MARSServer/…Resources.Base.pas:424,491,706 | Headers are read with `GetFormParamValue`: CORS preflight, X-Real-IP and debug do not work. |
| 65 | MARS/WiRL Resources.pas:84 | POST and PUT ignore the class name in the URL: the ClassName of the body wins. |
| 66 [V] | MARS/WiRL …Resources.Utils.pas:200 | `CountChars` starts from `AValue[0]`: AV with an empty string and out of bounds read. |
| 67 | MARS/WiRL …Resources.Utils.pas:340,353 | `CopyValuesToObject`: LProperty is not checked before use, and `Exit` is used instead of `Continue`. |
| 68 | MARS/WiRL …Resources.Base.pas:382 | `CheckRequiredIntegerField` raises an AV if the field is missing. |
| 69 | Brokers/IBX/InstantIBX.pas:381, DBX:815 | NULL Booleans and Floats are stored as 0. |
| 70 | Core/Instant.Neon.Serializers.pas:464 | `LId` is not cleared for every item: an item without an Id overwrites the previous object. |
| 71 | Core/Instant.Neon.Serializers.pas:433 | Serializing References fails with objects not stored yet. |
| 72 | Brokers/XML,JSON:605 | An insert with an existing Id overwrites the file without reporting errors. |
| 73 | Brokers/XML,JSON:536 | Dispose uses `Id` instead of `PersistentId` and ignores the result of DeleteFile. |
| 74 | Brokers/XML,JSON:1353 | The Id is put in the file name without escaping (path traversal with user-provided Ids). |
| 75 | Brokers/ADO/InstantADO.pas:1229 | Casting a `TADOTable` to `TADODataSet` raises EInvalidCast. |
| 76 | Brokers/ADO/InstantADO.pas:181 | `TInstantADOMSJetResolver` is never instantiated. |

## 4. Low severity (summary)
- **InstantPersistence:**
  - `WriteBuffer` clears IsChanged.
  - `Dereference` ignores the Retry parameter.
  - `InstantFindAttribute` returns an intermediate attribute.
  - `TInstantCache.Remove` removes without checking the identity of the object.
  - `InternalIndexOfInstance` uses the signature instead of the pointer.
  - `InternalAddReference` swallows exceptions and leaves a dangling pointer.
  - Orphan external Parts cause a nil dereference.
- **InstantBrokers:**
  - `GetSubqueryContext` overwrites the result.
  - `IsPrimarykeyAttribute` / `IsDescriptionAttribute` dereference nil in the else branch.
  - At line 1711 `AParams` is not checked.
- **Catalogs:**
  - IBFb recognizes the primary key only by the `RDB$PRIMARY` prefix and does not read descending indexes.
  - MSSQL filters the index fields only by index name.
  - In MySQL the column name of `SHOW TABLES` is built from the DatabaseName.
- **InstantCommand / TextFiler:**
  - An unterminated string raises no error.
  - `InternalClear` is incomplete.
  - `ReadMatching` fails at EOF.
  - `ReadNext` does not find patterns like "ab" in "aab".
- **InstantPresentation:**
  - `FNewObject` is never cleared.
  - `InsertObject` on an empty dataset is ignored.
  - `IncludeField` builds the name with a double dot.
  - `GetRecordSize` is a Word.
  - `TInstantBlobStream` in bmReadWrite does not register the change.
- **InstantMetadata:**
  - `foRequired` is lost on indexed fields.
  - `Assign` does not reset the validator.
- **InstantUtils / Classes / StandardValidators:**
  - `InstantConstArrayToVariant` reads the wrong fields of TVarRec.
  - The XML converter depends on the decimal separator of the locale.
  - `RemoveLastChar` in the validators.
- **REST:**
  - `FResponseBody` is not freed.
  - A body that is a JSON array leaves memory allocated.
  - `RetrieveModel` uses an uninitialized `LClassName`.
  - `CopyValuesFromObject` fails on float properties.
- **InstantCode:**
  - `DeleteItem` does not clear the variable.
  - `ReadIndentText` reads out of bounds.
- **InstantRemoteJSON.pas** (not included in any package):
  - destructor without override.
  - DELETE calls POST.
  - Variable used without initialization.

## Discarded after verification (not bugs)
- The Integer cast used by IsBroken on 64 bit.
- QuickSort.
- FreeCircularReferences.
- Nested commits and rollbacks of the brokers.
- FireDAC parameters.
- The MSSQL table query without a space before ORDER BY: tried on the local server, it works.
- InstantConnectionManager and InstantQueryBuilder.
