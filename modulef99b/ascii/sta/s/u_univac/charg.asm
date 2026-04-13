# . *****************************************************************
# . *****************************************************************
# . *****SOUS-PROGRAMME CHARG
# . *****************************************************************
#ASM          . CARTE ASM POUR ASSEMBLAGE DE CHARG.
# . CETTE CARTE DOIT ETRE REMPLACE PAR L"UTILISATEUR EN PRECISANT
# . LES DIFFERENT CHAMPS DE LA CARTE.
 AXR$
 ASCII
$(2)
CHARG*   SX        X11,*MEMX11
         DS        A1,MEMA1
         SA,H1     A0,A1    . A1=NOMBRE D'ARGUMENTS
         SSL       A1,18
         JZ        A1,APPEL   . APPEL DE L'UTILITAIRE SI A1 NUL
         LA        A2,A1
         A,H2      A2,A0    . CALCUL DE L'ADRESSE DU MOT DECRIVANT L'ARG
         ANA,U     A2,1
         LA,H2     A2,0,A2     . A2=ADRESSE DE L'ARGUMENT
         SA        A2,UTIL,A1   . ON PASSE CE MOT DERRIERE LE LMJ
         ANA,U     A1,1        . NOMBRE D'ARGUMENTS DECREMENTE
         J         CHARG+4    . ET ON RECOMMENCE
APPEL    SA,H1     A0,A1      . APPEL DE L'UTILITAIRE
         SSL       A1,18        . NOMBRE D'ARGUMENTS DANS A1
         LA        A0,RETOU   . (A0)=   J   RETOU+1
         SA        A0,UTIL+1,A1  . RANGEMENT DERRIERE LES ARGUMENTS
         SPD       A0
         S         A0,INMOD
         AND,U     A0,-8
         LPD       0,A1
         LA,H2     A0,MEMX11
         A,U       A0,1
         SA        A0,MEMX11
         AN,U      A0,MEMX11+1
         TG,U      A0,30
         J         ERR
         DL        A1,MEMA1
UTIL     LMJ       X11,4,X11   .  APPEL DE L'UTILITAIRE
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         +         0
         LA        A0,PRINT
         ER        PRINT$
         ER        EXIT$
RETOU    J         RETOU+1
         L         X11,INMOD
         LPD       0,X11
         LX        X11,MEMX11
         ANX,U     X11,1
         SX        X11,MEMX11
         LX        X11,*MEMX11
         J         0,X11
MEMX11   +         $+1
         RES       30
INMOD    RES       1
MEMA1    RES       2
PRINT    +         5,$+1
         'TROP DE RECURSIVITE DANS CHARG'
         END


