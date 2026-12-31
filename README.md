# PWM

This is PassWord Manager (PWM) written in Free Pascal. It uses a Rijndael (4096-Bit Key) to store its data in its database. Do not leave the programm open for long times its security is only existing when closed.

![](images/preview_main.png)

Features:
- multi user
- easy to use
- password generation
- link storage
- search while typing
- the clipboard is cleared after some seconds, the database is locked after some minutes without input (see preferences)
- Windows / Linux supported

| Shortcut | |
| --- | --- |
| Ctrl + F | search, Return jumps into the list |
| Ctrl + C / Ctrl + B | copy password / username of the selected dataset (in the list) |
| Ctrl + U | open URL (in the list) |
| Ins / Ctrl + E or Return / Del | add / edit / delete dataset |
| Ctrl + S | save |
| Ctrl + L | lock database |
| Esc | clear search, close |

#### Login screen
![](images/preview_password.png)

#### Add new password
![](images/preview_add.png)

#### User managament
![](images/preview_usermanagement.png)

## License
  See the file license.md, located under:<br>
  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md<br>
  for details about the license.

Warranty: There is no warranty use on your own risk!

## What needs to be done to compile the code ?

1. Install Lazarus IDE from https://www.lazarus-ide.org/
2. Install the following packages into the Lazarus IDE (from online package manager):   
    - Unique Instance
    - dcpcrypt

