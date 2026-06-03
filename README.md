# Turtle In the Desert (TID)

Pour compiler
```
dune build
```

Pour lancer
```
./_build/default/main.exe < exemples/simple_koch.tid
```

## Learn by example
### Les boucles
#### Pour à
```
Pour i=1 à 100
    Avancer i;

Pour j=0 à 10
Début
    Avancer j;
    Tourner 10;
Fin;
```

#### Tant que () faire
```
Var x = 0;
Tant que (x < 10) Faire
Début
    Avancer 10;
    Tourner 10;
    x = x + 1;
Fin;
```

#### Repeter n Fois
```
Repeter 10 Fois
Début
    Avancer 10;
    Tourner 10;
Fin;
```

### Les fonctions
```
Fonction name(arg1,...,argn)
Début
    Avancer 10;
Fin;

name(1,..,noir);
```

### Les expressions arithmétique
```
1 + 1; # Le plus
1 * 2; # Le fois
1 / 1; # La division entière
1 - 1; # Le moins
1 mod 2; # Le modulo
2 ** 3; # La puissance

1 == 1; # La comparaison d'égalité
1 <= 1; # La comparaison plus petit ou égal
1 >= 1;
1 != 1;
1 < 1;
1 > 1;

vrai;
faux;
vrai && faux;
vrai || faux;
!vrai; # faux
```

### Les randoms
#### randBound
Donne un entier entre a et b inclus
```
Var x = randBound(1,10); # [1;10] au sens des entiers
```
#### randList
Donne un element qui fait partie des arguments
```
Var x = randList(1,2,3,4); # [1;4] au sens des entiers
Var y = randList(bleu,vert,rouge,noir);
```

### Les blocs conditionnels
#### SI
```
Si vrai Alors Avancer 10 Sinon Avancer -10;

Si vrai Alors Avancer 100;
```


### Le commentaire
Ils sont designé par `#` et vont jusqu'à la fin de la ligne

### Les fonctions graphiques
```
BaisserPinceau;
LeverPinceau;
Avancer 10;
Tourner 90;
CouleurPinceau noir;
```