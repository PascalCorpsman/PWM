Resourcestring
  RF_About = 'PWM - Password Manager ver. %s' + LineEnding +
    'LCL widgetset: %s' + LineEnding + LineEnding +
    'Author: Corpsman' + LineEnding +
    'Homepage: http://www.Corpsman.de' + LineEnding + LineEnding +
    'License:' + LineEnding +
    '   This program is postcardware, see Homepage' + LineEnding +
    '   for further details.' + LineEnding + LineEnding +
    'Warranty: There is no warranty use on your own risk!' + LineEnding + LineEnding +
    'Encryption algorithm: Rijndael' + LineEnding + LineEnding +
    'Descrption:' + LineEnding +
    '   This is a simple password manager' + LineEnding +
    '   do not leave the programm open for long times' + LineEnding +
    '   its security is only existing when closed.';
  R_NoDatabaseLoaded = 'No Database loaded.';
  R_LanguageFileRequired = 'Specify a path after --language=.';
  RF_LanguageUnavailable = 'Language file not found or invalid: %s';
  R_NoValidDatabase = 'Error, no valid database loaded.';
  R_NothingSelected = 'Error, nothing selected.';
  R_ServerPassword = 'Please enter password for server:';
  R_InvalidPassword = 'Error, invalid password.';
  RF_LoginAsFailed = 'Failed to login as : %s';
  R_UploadDone = 'The database was uploaded.';
  R_UploadWithoutSave = 'There are unsaved changes. Do you want to save them before uploading ?' + LineEnding + LineEnding + '"No" uploads the last saved state.';
  R_UploadFailed = 'Failed to upload database.';
  R_DownloadFailed = 'Error, unable to download database.';
  R_MergeWithoutSave = 'There are unsaved changes. Do you want to save them before merging ?';
  R_CloseWithoutSave = 'There are unsaved changes. Do you want to save them before closing ?' + LineEnding + LineEnding + '"No" discards all changes.';
  R_OpenWithoutSave = 'There are unsaved changes. Do you want to save them before opening another database ?' + LineEnding + LineEnding + '"No" discards all changes.';
  R_NewWithoutSave = 'There are unsaved changes. Do you want to save them before creating a new database ?' + LineEnding + LineEnding + '"No" discards all changes.';
  R_FileAlreadyExists = 'Error, file already exists, please choose a other filename.';
  RF_OverwriteFile = 'The file already exists. Do you want to replace it ?' + LineEnding + '%s';
  RF_ConnectedAs = 'Connected as %s to: %s';
  R_Add = 'Add';
  R_Edit = 'Edit';
  R_DescriptionMissing = 'Please enter a description or a username.';
  R_DiscardChanges = 'Do you want to discard your changes ?';
  R_View = 'View';
  RF_DataSetExists = 'There is already a dataset with the description "%s" and the username "%s".';
  RF_DataSetExistsNoRights = 'There is already a dataset with the description "%s" and the username "%s", but you don''t have the rights to access it.';
  R_SaveDone = 'Save done.';
  R_RotationAdminRequired = 'Only an administrator of the open database can rotate the vault key.';
  R_RotationExplanation = 'Each account must enter its current password. PWM will write a new database with a fresh vault key and continue using that file. The original file is not changed.';
  R_RotationDone = 'The vault key was rotated and the new database is now open. The original file was not changed.';
  RF_RotationSaveFailed = 'Could not save the rotated database: %s';
  R_DatabaseWriteIncomplete = 'The encrypted database was not written completely.';
  RF_IncompleteDatabaseNotRemoved = 'The incomplete database could not be removed: %s';
  R_NothingToSave = 'There are no changes to save.';
  R_Warning = 'Warning';
  RF_PasswordPrompt = 'Please enter password for: %s';
  RF_FileChanged = 'The database file was changed by somebody else since you opened it:' + LineEnding + '%s' + LineEnding + LineEnding +
    'If you save now these changes are lost, except you already took them over with "Merge other database".' + LineEnding + LineEnding + 'Do you want to save anyway ?';
  RF_SavePrompt = 'Please enter your password to save: %s';
  R_Copy = 'Copy';
  R_Open = 'Open';
  RF_EntryCount = '%d entries';
  RF_EntryCountFiltered = '%d of %d entries';
  R_Password = 'Password';
  R_Username = 'Username';
  RF_Copied = '%s copied.';
  RF_CopiedCountdown = '%s copied, the clipboard will be cleared in %d s.';
  R_ClipboardCleared = 'The clipboard was cleared.';
  RF_FieldIsEmpty = 'The field "%s" is empty.';
  RF_DeleteDataSet = 'Do you really want to delete the dataset "%s" ?';
  RF_Deleted = '"%s" was deleted.';
  R_StartHint = 'Open an existing database or create a new one.';
  R_Locked = 'The database is locked.';
  R_LockedUnsaved = 'There are unsaved changes.';
  RF_Unlock = 'Unlock %s';
  RF_MergeDone = 'Merge done, added: %d, overwritten: %d';
  R_Overwrite = 'Overwrite';
  R_Ignore = 'Ignore';
  RF_MergeRightsExtended = 'The Following datasets are alredy existed, but the user didn''t have access rights to it. The rights are now extended, but the content was not changed. Please repeat merge process.' + LineEnding + '%s';
  R_Letters = 'Letters';
  R_SpecialCharacters = 'Special characters';
  R_Numbers = 'Numbers';
  RF_InvalidPasswordLength = 'Error, the password length has to be between 1 and %d.';
  R_NoPasswordCharacters = 'No characters match the password generator settings.';
  RF_CryptoRandomFailed = 'The operating system could not provide secure random data (%s).';
  R_CryptoRandomEmpty = 'The operating system returned no secure random data.';
  R_OnlyUppercase = 'only uppercase';
  R_LoadSourceFailed = 'Error could not load source database.';
  R_NothingToMerge = 'Database to merge is a subset or equal to actual database.' + LineEnding + 'Nothing to merge.';
  RF_EnterPasswordFor = 'Enter password for: %s';
  R_NoUserSelected = 'Error, no user selected.';
  R_NoDataSetsSelected = 'Error, no datasets to edit selected.';
  R_RemoveOwnRights = 'Removing rights for current user.' + LineEnding + LineEnding + 'Datasets will instant not accessable anymore. Proceed ?';
  RF_DeleteUser = 'Do you really want to delete the user "%s" ?';
  RF_DeleteUserAndData = 'Do you really want to delete the user "%s" and all datasets that nobody else has access to ?';
  RF_RemoveRightsFailed = 'The user access rights could not be removed from:' + LineEnding + '%s';
  R_PasswordChanged = 'Successfully changed password.' + LineEnding + LineEnding + 'The new password is valid as soon as the database is saved.';
  RF_EnterNewUserPassword = 'Enter password for %s:';
  R_PasswordVerification = 'Password verification';
  RF_RepeatUserPassword = 'Please repeat password for user: %s';
  R_PasswordVerificationFailed = 'Error, password verification differs from first given password, no change.';
  R_NoPasswordSet = 'Error, no password set.';
  R_NewPasswordsDiffer = 'Error, new password and reentered password differ';
  R_OldAndNewPasswordsMatch = 'Error, old passord is the same as the new password.';
  RF_LoginSucceeded = 'Successfully logged in as: %s';
  R_OldPassword = 'Old password';
  R_EnterOldPassword = 'Please enter old password';
  R_NewPassword = 'New password';
  R_EnterNewPassword = 'Please enter New password';
  R_NoChange = 'Error, no change.';
  R_WhitespacePassword = 'Error, new password is only space empty.';
  R_ServerPasswordChanged = 'Password change succeed.';
  R_ServerPasswordChangeFailed = 'Failed to set new password.';
  R_LoginFailed = 'Login failed.';
  RF_DeletePermissionMissing = 'Missing permission to delete: %s';
  R_DataSetNotFound = 'Error, could not locate dataset.';
  RF_OverwritePermissionMissing = 'Missing permission to overwrite: %s';
  R_AddUsersPermissionMissing = 'Error, you do not have permission to add new users.';
  R_UserLimitReached = 'Error, reached maximum number of users allowed.';
  R_InvalidUsername = 'Error, Invalid username';
  RF_InvalidNewUserPassword = 'Error, Invalid password for: %s';
  RF_UserAlreadyExists = 'Error, User %s already exists.';
  RF_InvalidUserPassword = 'Error, invalid password for: %s';
  RF_UserNotFound = 'Error, could not find user: %s';
  RF_UserRightsNotFound = 'Error, could not get userrights for: %s';
  R_DeleteUsersPermissionMissing = 'Error, you do not have permission to delete other users.';
  R_DeleteOwnUser = 'Error, it is not allowed to delete the user that is actual logged in.';
  RF_DataSetWouldBeInaccessible = 'Error, after deleting the user: "%s" , the dataset: "%s" will not be accessable anymore.';
  R_PasswordChangeUnknownError = 'Unknown error, while password change.';
  R_InvalidDatabasePassword = 'Error, could not decrypt master database key, invalid password.';
  RF_PasswordChangeUserNotFound = 'Error, can not find user: %s';
  R_SaveInvalidUser = 'Error: invalid user, nothing is stored.';
  RF_SaveFailed = 'Error, the database could not be saved, the changes are only in memory.' + LineEnding + '%s' + LineEnding + LineEnding + '%s';
  R_FileIsReadOnly = 'The file is write protected.';
  RF_CopyStoredAs = 'A complete copy was stored as: %s';
  R_MasterKeyUnavailable = 'Error could not decrypt master database key.';
  RF_FileNotFound = 'File not found: %s';
  R_InvalidFileVersion = 'Invalid file version, pleas upgrade PWM to newest version.';
  R_DecryptionFailed = 'Decryption failed.';
  R_DatabaseInvalid = 'The database is damaged or incomplete.';
  RF_NoDatabaseFile = 'The file can not be read, is damaged or not a PWM database:' + LineEnding + '%s';
