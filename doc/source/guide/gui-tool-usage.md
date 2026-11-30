---

uid: SmartSetup.GUIToolUsage

---
# GUI tool usage

## Main Screen

Alternatively to command-line, you can use the GUI tool. Just launch `tmsgui.exe` executable. 

If the working folder is not initialized, it will first ask you what servers you want to enable:

{{#image}}tmsgui-welcome-dialog.png{{/image}}

Here, you can choose if you want to manage **tms** products, if you want to manage products from the **community** server, both or none.

{{#Note}}
If you don't select any server, you can still work offline. This can be useful in a machine without internet connection, where you can restore a backup and install it.
{{/Note}}


If you enable the tms server, you will get another dialog asking you for the credentials:

{{#image}}tmsgui-login.png{{/image}}

And then you should arrive at the main view:

{{#image}}tmsgui-main-screen.png{{/image}}

At the top, we have the toolbar:
- **Install**: downloads and installs the selected products. Equivalent to the [tms install](xref:SmartSetup.Command.Install) command.
- **Uninstall**: uninstalls the selected products. Equivalent to the [tms uninstall](xref:SmartSetup.Command.Uninstall) command.
- **Build**: by default, it does a full build of the selected products. You can right click it and select **Partial Build** if you prefer to build only what has changed. Equivalent to the [tms build](xref:SmartSetup.Command.Build) `-full` and [tms build](xref:SmartSetup.Command.Build) commands.
- **Refresh**: reloads the product list. You will likely not need to press this button since we refresh automatically.
- **Backup**: creates a backup file. See [Backup and restore](#backup-and-restore).
- **Restore**: restores products from a backup or snapshot file. See [Backup and restore](#backup-and-restore).
- **SBOM**: generates SBOM files for the selected products. Equivalent to the [tms sbom-generate](xref:SmartSetup.Command.SbomGenerate) command. When it finishes, it shows the files that were created, and you can regenerate the ones that were skipped because they already existed.
- **Doctor**: runs [tms doctor](xref:SmartSetup.Doctor) in a console window, where you choose whether you want to only diagnose, confirm each fix, or apply all fixes automatically.
- **Configure**: opens a menu with:
  - **Common settings**: opens the [Settings dialog](#settings).
  - **TMS credentials**: asks for new credentials. Equivalent to the [tms credentials](xref:SmartSetup.Command.Credentials) command.
  - **Open config file**: creates (if missing) and opens the YAML configuration file. Equivalent to the [tms config](xref:SmartSetup.Command.Config) command.

Just below the toolbar, we have the selection pane. From left to right:
- **Search box**: type to find the product you want to install. **Note** You don't need to have the focus in the search box to type. You can just type while you are focused in the main grid, and the search box will fill anyway.
- **Filter pane**: select whether to see all available products, or only installed ones.
- **Server selection box**: this box allows filtering the results by server, if there is more than one available. Clicking in the label will send you to the configuration place where you can select which servers to use.

After the selection pane, we can see:
- **Product list**: a list of all products installed or available. Press Ctrl+A to select all the products in the list. The selection is kept when the list is refreshed or filtered.
- **Details panel**: shows information about the selected products. See [Details panel](#details-panel).
- **Output tab**: shows the output of the current command-line being executed. For long-running commands like installing and building, you can switch to it to follow the progress of the execution.
- **Status bar**: at the bottom of the main window, the GUI displays the current working folder, and the current Smart Setup version. Click the working folder to switch to another folder.


While a command is running, a spinning indicator shows in the toolbar, and the progress is also shown in the taskbar button. You can press **Cancel** to stop it.

## Details panel

When you select a single product, the details panel shows its description, and buttons to install it, install another version, or uninstall it. If the product defines a `homepage` or a `version history url` in its [tmsbuild.yaml](xref:SmartSetup.CreatingBundles#application-section), the panel shows links to them. For installed products, you can also see which Delphi versions the product is installed in.

When you select more than one product, the panel lets you install or uninstall all of them at once.

## Settings

The **Common settings** dialog lets you edit the most common settings in `tms.config.yaml` without editing the YAML file:

- **General**: the alternate registry key, to install the components in a different registry key of Rad Studio. Leave it empty to use the default key.
- **Servers**: add, remove, enable or disable servers, and set their name, URL and type.
- **Products**: settings for all products, or for specific products: whether to register them in the IDE, the Delphi versions and platforms to build for, debug dcus, and defines. When you add a define, the dialog shows the defines that the installed products accept, with their descriptions.

Settings that are not in this dialog can still be edited with **Edit Config File**.

## Backup and restore

The **Backup** button creates a backup file with [tms backup](xref:SmartSetup.Command.Backup). You can back up all the products from a server, or only the selected products, and choose to use the latest versions or to choose the version of each product. When the backup is created, a dialog shows the products in the file.

The **Restore** button restores a backup file (`.snapshot.zip`) or a snapshot file (`.snapshot.yaml`) with [tms restore](xref:SmartSetup.Command.Restore). You can choose whether to register the products in the IDE, and either restore all the products in the file or select the ones you want. The list shows, for each product, whether it will be restored from the backup file or downloaded from its server.

## Errors
When there are errors, an error pane will show at the bottom:

{{#image}}tmsgui-errors.png{{/image}}

The error pane contains a history of both successful and unsuccessful operations, with the latest at the top. Operations that had errors will have a red cross at the left. At the right, there are two buttons see the details of the command, or open the HTML log with the full information of what happened.

{{#Note}}
By default, the error pane shows up **only if there is any error**, to avoid uncluttering the interface. But at any time, you can grab the bar above the progress bar and move it up, to reveal the log of actions, even if there was no error.
{{/Note}}

## Working offline

The welcome screen that shows when the working folder is not initialized has a **Cancel** button to close the app without initializing the folder. If you disable all servers, SmartSetup works offline with the products you already have. You can also go to the "Server" section of the configuration and unselect them all.

## Versioning

While by default SmartSetup installs the latest versions of the selected products, you can install any available [version](xref:SmartSetup.Versioning) of any product.

### Installing a version
To install a specific version, right click in the product:

{{#image}}tmsgui-main-right-click.png{{/image}}

And select "Install version":

{{#image}}tmsgui-install-version.png{{/image}}

{{#Note}}
For products hosted in an API server like tms, this dialog will show the versions available in the server. For products hosted in a git repository, it will show all the tags in the repository. For example, for Spring4D it will show:

{{#image}}tmsgui-install-version-community.png{{/image}}
{{/Note}}

{{#Important}}
For products hosted in git, you can select any tag from the list, but also type any **branch name** or **commit id**. You can select any commit, not just tagged ones.
{{/Important}}

### Pinning a version

After installing any version (including the latest), you can right click again in the product and **Pin** the product to that version. Pinned products will show with a pin in the status column, and will stay in that version until you unpin them.

