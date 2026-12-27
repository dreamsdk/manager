unit StrRes;

{$mode objfpc}{$H+}

interface

resourcestring
  // Generic (KallistiText, KallistiPortsText and DreamcastToolText are in KOSInst)
  DreamcastToolSerialText = 'Dreamcast Tool Serial (RS-232)';
  DreamcastToolInternetProtocolText = 'Dreamcast Tool Internet Protocol (IP)';
  DialogInformationTitle = 'Information';
  DialogQuestionTitle = 'Question';
  DialogWarningTitle = 'Warning';
  DialogErrorTitle = 'Error';

  // Main
  ElevatedCaption = '%s [Elevated]';
  MailToSubject = '[KallistiOS] Question regarding the port: %s';
  RestoreDefaultsText = 'Are you sure to restore Options and Dreamcast Tool settings to their defaults?';
  UserInterfaceNotInstalledText = 'Not installed';
  UserInterfaceInstalledText = 'OK';
  EverythingText = 'Everything';
  UpdateProcessInstallSuccessText = '%s was successfully installed.';
  UpdateProcessUpdateSuccessText = '%s was successfully updated.';
  UpdateProcessUninstallSuccessText = '%s was successfully uninstalled.';
  UpdateProcessUpdateUselessText = '%s is up-to-date.';
  UpdateProcessAllKallistiPortsInstalled = 'The request to install all KallistiOS Ports is complete.\nYou can check the actually installed ports in the KallistiOS Ports tab.';
  UpdateProcessAllKallistiPortsUninstalled = 'The request to uninstall all KallistiOS Ports is complete.\nYou can check the actually uninstalled ports in the KallistiOS Ports tab.';
  InstallAllKallistiPorts = 'Are you sure to install all KallistiOS Ports at once?';
  UninstallAllKallistiPorts = 'Are you sure to uninstall all KallistiOS Ports at once?';
  InvalidInternetProtocolAddressFormat = 'Use 3 digits!';
  InvalidInternetProtocolAddressValue = 'Invalid IP';
  InvalidMediaAccessControlAddressFormat = 'Use 2 digits!';
  InvalidMediaAccessControlAddressValue = 'Invalid MAC';
  NoNetworkAdapterAvailable = 'No connected Network Adapter was found on your system. Please verify the connection state.';
  NoSerialPortAvailable = 'No Serial Port was found on your system.';
  DreamcastToolTestSuccessText = 'The Dreamcast is connected and ready to receive your programs.';
  DreamcastToolTestUnsupportedText = 'The installed dc-tool script is too old to test the connection. Please update it.';
  DreamcastToolTestFailedText = 'The connection test failed.'#10#10'%s';
  DreamcastToolTestRunningText = 'Testing...';
  DreamcastToolTestQuitText = 'A connection test is in progress. Do you want to stop it and quit?';
  UninstallKallistiSinglePort = 'Are you sure to uninstall %s?';
  InstallOrUpdateRequiredDoItNow = 'A management operation of KallistiOS components is necessary. Do it now?';
  HostToolsMissingKallistiSinglePort = 'Unable to install %s, as the following tools weren''t detected: %s.';
  HostToolsMissingAllKallistiPorts = 'Note: %s couldn''t be detected, so these KallistiOS Ports will fail to install: %s.';
  ResetRepositoryQuestion = 'This will delete the %s repository on the disk, losing all your changes if any.\nYou will need to select an online repository URL then perform an Update operation.\nAre you sure to continue?';
  ResetRepositoryDone = '%s repository deleted.';
  ResetRepositoryConfirmUpdate = 'Perform the Update operation now?\nYou may do the Update operation later in the %s tab.';
  ResetRepositoryWarningUpdate = 'An Update operation is required to ensure the installation''s integrity. Do it now?\nYou may do the Update operation later in the %s tab.';
  InternetConnectionNeeded = 'This feature requires Internet connection.';
  FailedToResetRepository = 'Failed to reset the %s repository. You have to delete it manually.';
  ConfirmCodeBlocksMessage = 'Are you sure to %s the Code::Blocks integration?';
  ConfirmCodeBlocksInstallation = 'install';
  ConfirmCodeBlocksUninstallation = 'uninstall definitely';
  ConfirmCodeBlocksReinstall = 'Are you sure to reinstall the Code::Blocks integration?\nThis will reinstall only for the already installed users.\nYou need to uninstall and install again the patch to enable for new users.';
  CodeBlocksInstallationDirectoryNotExists = 'The specified Code::Blocks installation directory does not exists.';
  CodeBlocksInstallationDirectoryInvalid = 'Code::Blocks is not installed in this directory.';
  CodeBlocksIncorrectHash = 'The installed Code::Blocks version was NOT recognized.\nThere is no guarantee that it will work. Continue anyway?';
  CodeBlocksNoAvailableUsers = 'No user account has a Code::Blocks profile yet, so the integration wouldn''t be enabled for anyone.\nClick Initialize... first (or start Code::Blocks once in the user session), then Refresh and Install again.';
  CodeBlocksConfirmInitializeProfile = 'This will create the required files to enable Code::Blocks integration for all the users on this computer.\nAlternatively, you may start Code::Blocks once on the user session where you want to enable the integration.\nContinue?';
  ConfirmVisualStudioCodeInstall = 'Are you sure to install the extension in %s for all the users of this computer?';
  ConfirmVisualStudioCodeReinstall = 'Are you sure to reinstall the extension in %s?\nThis will also install it for the users who don''t have it yet (e.g. new user accounts).';
  ConfirmVisualStudioCodeUninstall = 'Are you sure to uninstall definitely the extension from %s for all the users?';
  VisualStudioCodeNotDetected = '%0:s was not detected on this computer.\nPlease install %0:s, then click Refresh.';
  VisualStudioCodeExtensionNotFound = 'The extension package was not found, please reinstall DreamSDK:';
  VisualStudioCodeDetectedCaption = '%s Installation (version %s):';
  VisualStudioCodeNotDetectedLabel = '%s was not detected. Install it, then click Refresh.';
  VisualStudioCodeInstallationCaption = '%s Installation:';
  VisualStudioCodeUsersInstalledCaption = '%s for %s Enabled Users:';
  VisualStudioCodeUsersInstalledLabel = 'Users below may use %s in %s now.';
  VisualStudioCodeUsersAvailableLabel = 'Users below may use %s in %s by installing the extension.';
  UnknownElevatedTask = 'Unknown elevated task!';
  PleaseVerifyRepositories = 'Repositories settings are incorrect!';
  GitNeeded = 'Git is needed to use this feature.';
  UnableToInstallPackageText = 'An error occured when installing the requested packages.';
  PackageUpdateAvailable = 'A new version of %s is available (%s). Download it now?';
  PackageUpToDate = '%s is up-to-date.';
  UnableToRetrieveRemotePackageVersion = 'Unable to check if %s is up-to-date.\nPlease check your Internet connection.';
  TerminalOptionsWindowsPrompt = 'Prompt';
  TerminalOptionsWindowsTerminal = 'Terminal';
  WindowsTerminalInstallText = 'Are you sure to install the Windows Terminal integration?';
  WindowsTerminalInstallFailedText = 'An error occured while installing the Windows Terminal integration... Try to reinstall Windows Terminal.';
  WindowsTerminalUninstallText = 'Are you sure to uninstall the Windows Terminal integration?';
  WindowsTerminalUninstallFailedText = 'An error occured while uninstalling the Windows Terminal integration... You may remove the profile manually directly in Windows Terminal.';
  ConfirmComponentsChangePendingCancel = 'A change request for components is pending.\nTo take it into account, you must click on Apply.\nClick OK to abort your request or Cancel to review it.';
  KallistiMainButtonUpdate = '&Update...';
  KallistiMainButtonRebuild = '&Rebuild...';
  UnableToEditFile = 'Unable to open this file in the text editor:\n%s';
  RepositoryOfflineStatusOnline = 'Online';
  RepositoryOfflineStatusOffline = 'Offline';
  UsePacmanToManageOnMSYS2 = 'Since you are using MinGW-w64/MSYS2 as a foundation, you need to use the "pacman" tool directly from %s Shell.';

  // Progress
  SendingCancelSignal = 'Sending abort signal, please wait...';
  CancelDialogCaption = 'Warning';
  CancelDialogText = 'Are you really sure to cancel? This may let your installation in an unpredictable state.';
  CloseButtonCaption = '&Close';
  CancelButtonCaption = '&Cancel';
  OperationSuccessfullyTerminated = 'Operation terminated.';
  OperationAborted = 'Operation aborted.';
  OperationDoneWithErrors = 'Operation terminated with errors.';
  OperationDoneWithErrorsPostInstall = 'Sorry, everything was successfully installed...'
    + sLineBreak + '...but some errors happened while doing the initial libraries/utilities compilation and build.'
    + sLineBreak + 'You may save the log in that window and search for the ''error:'' and ''fatal:'' keywords.'
    + sLineBreak + 'To solve the issue, you may read the documentation, especially the FAQ.'
    + sLineBreak + 'After saving the log, you may click on the ''Close'' button to continue the Setup process.';
  OperationErrorMemoText = '*** %s';

  // ShellThd (KallistiOS installation strings are in KOSInst)
  KallistiPortOperationText = 'KallistiOS Port %s %s';
  KallistiPortOperationInstallText = 'Installation of %s';
  KallistiPortOperationUpdateText = 'Update of %s';
  KallistiPortOperationUninstallText = 'Uninstallation of %s';
  KallistiOperationText = 'KallistiOS Management';
  KallistiPortsOperationText = 'KallistiOS Ports Management';
  KallistiPortInstallText = 'Installing the KallistiOS Port...';
  KallistiPortUninstallText = 'Uninstalling the KallistiOS Port...';
  KallistiPortUpdateText = 'Updating the KallistiOS Port...';
  KallistiPortsInstallText = 'Installing all KallistiOS Ports...';
  KallistiPortsUninstallText = 'Uninstalling all KallistiOS Ports...';
  PostInstallOperationText = '%s Setup';

  // PackageManager | Unpack
  UnpackingText = 'Unpacking...';
  UnpackOfflineQuestion = 'This will delete the %s directory on the disk, losing all your changes if any.\nThen the corresponding offline package will be installed.\nPerform an Update operation to apply the changes.\nAre you sure to continue?';
  UnpackConfirmationText = 'This will update the components%s%s. Continue%s?';
  UnpackConfirmationPayAttentionText = ', but pay attention: ';
  UnpackConfirmationAndKeywordText = 'and';
  UnpackConfirmationInvalidToolchainsText = 'Stable toolchain is incompatible with your current OS';
  UnpackConfirmationInvalidPythonText = 'Python %s %s-bit runtime was not detected';
  UnpackConfirmationQuestionAnywayText = ' anyway';

implementation

end.

