import subprocess
import re
def execute_command(command, input_filename):
    with open(input_filename, 'r') as input_file:
        process = subprocess.Popen(
            command,
            stdin=input_file,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            shell=True,
            text=True
        )
        stdout, stderr = process.communicate()
    return process.returncode, stdout, stderr

def read_file(nom_fichier):
    with open(nom_fichier, 'r', encoding='utf-8') as fichier:
        contenu = fichier.read()
    return contenu

# Partie 1
to_test = [
    ["exemples/I/arith.tid","exemples/I_correction/arith.tid",True],
    ["exemples/I/div_by_zero_1.tid","exemples/I_correction/div_by_zero_1.tid",False],
    ["exemples/I/div_by_zero_2.tid","exemples/I_correction/div_by_zero_2.tid",False],
    ["exemples/I/sortie_canvas.tid","exemples/I_correction/sortie_canvas.tid",False],
    ["exemples/II/couleur_invalid.tid","exemples/II_correction/couleur_invalid.tid",False],
    ["exemples/II/couleur_valid.tid","exemples/II_correction/couleur_valid.tid",True],
    ["exemples/III/declar_declar.tid","exemples/III_correction/declar_declar.tid",False],
    ["exemples/III/declar.tid","exemples/III_correction/declar.tid",False],
    ["exemples/III/no_declar.tid","exemples/III_correction/no_declar.tid",False],
    ["exemples/III/valid_var.tid","exemples/III_correction/valid_var.tid",True],
    ["exemples/IV/assoc_then_else.tid","exemples/IV_correction/assoc_then_else.tid",True],
    ["exemples/IV/block_reach.tid","exemples/IV_correction/block_reach.tid",True],
    ["exemples/IV/block_reach_abuse.tid","exemples/IV_correction/block_reach_abuse.tid",False],
    ["exemples/IV/simple_ifte.tid","exemples/IV_correction/simple_ifte.tid",False],
    ["exemples/V/function_reach.tid","exemples/V_correction/function_reach.tid",False],
    ["exemples/V/rec_function_reach.tid","exemples/V_correction/rec_function_reach.tid",True],
    ["exemples/V/f_too_few.tid","exemples/V_correction/f_too_few.tid",False],
    ["exemples/V/f_too_much.tid","exemples/V_correction/f_too_much.tid",False]
]

if __name__ == "__main__":
    for (inp,out,shloud_exit_0) in to_test:
        returncode, stdout, stderr = execute_command("_build/default/main.exe", inp)
        if shloud_exit_0 and returncode != 0 :
            print(inp)
            exit(1)
        a = read_file(out).replace(" ","").split("\n")
        if returncode == 0:
            b = stdout.replace(" ","").split("\n")[:-1]
        else :
            b = stderr.replace(" ","").split("\n")[:-1]
        for ai,bi in zip(a,b):
            bi = re.sub(r'[\x00]+', '', bi)
            if ai != bi:
                print(inp)
                print(a)
                print(b)
                print(ai)
                print(bi)
                exit(1)
    