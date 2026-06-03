import os
import tester
def find_tid_files(directory):
    tid_files = []
    for file in os.listdir(directory):
        if file.endswith('.tid') and os.path.isfile(os.path.join(directory, file)):
            tid_files.append(directory + "/" + file)
    return tid_files

tid_files = find_tid_files("./exemples")

for file in tid_files:
    print(file)
    with open(file,"r") as f:
        print(*f.readlines())
    returncode, stdout, stderr =tester.execute_command("_build/default/main.exe",file)