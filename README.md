# PWM

PWM is a password manager written in Free Pascal. It encrypts the database contents using Rijndael in CBC mode with a 256-bit key derived using SHA-256. Lock the database when you are not using it.

![PWM main window showing three example entries](images/preview_main.png)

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
![Login dialog for the demo vault](images/preview_password.png)

#### Add new password
![Add password dialog with an example entry and password generator](images/preview_add.png)

#### User management
![User management dialog with demo users, access rights, and vault key rotation](images/preview_usermanagement.png)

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

