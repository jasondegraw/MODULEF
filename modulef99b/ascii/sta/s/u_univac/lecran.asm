# . PROGRAMME PERMETTANT DE CREER LES DIFFERENTES BIBLIOTHEQUES
# . APRES LECTURE ET CONVERSION DE LA BANDE FOURNIE PAR L'IRIA
# . VERSION - UNIVAC - CCSA
# . MOLLE JEAN-PIERRE
# . TEL : 01-90-11 POSTE : 84-72
#ASG,T CTS$FILE.,F40///2000
#CTS,N TPF$.
SET LIB='@'
NEW SPLIT
NUM
10 F /UPDATE (2)           % TROUVER UN SEPARATEUR
J 30 NO FIND              % FIN DU FICHIER
F . +0                   % EST CE UNE BIBLI
J 20 NO FIND               % NON
L , +0 (21)            % ISOLER SON NOM
J 15 IF LIB='@'
LIS S
15 SET LIB=TXT(0,21,CR()-1)    % LE RANGER
CSF 'ASG,UP %LIB%.,F40///256,DB3312'
A FILE %LIB%              % SAUVEGARDE BIBLI
J -                       % BOUCLER
20 L , +0 (21)            % ISOLER LE NOM DU PROG
SET PROG=TXT(0,21,CR()-1)   % LE RANGER
SET DEB=P()+1             % PREMIERE LIGNE DU PROG
L '   END   ' (3,25)    % TROUVER LA FIN DU PROG
SET FIN=P()               % MEMORISER
SAVE %PROG% %DEB%,%FIN%               % LE RANGER
D 1,%FIN%
J -                       % BOUCLER
30 LIS S                  % CONTENU DERNIERE BIBLI
J +
*SUB SPLIT
D A
A BRI ON
OLD 1,1 MODULF.
CALL SPLIT
#FIN













# . SOUS-PROGRAMME LECRAN
# . CE SOUS-PROGRAMME A ETE ECRIT PAR LE C.C.S.A. IL EST UTILISE DANS
# . LA VERSION DE L'ACCES DIRECT FOURNIE PAR LE C.C.S.A.
# . BUT :
# . CE SOUS PROGRAMME PERMET DE LIRE ET D'ECRIRE SIMULTANEMENT DANS
# . UN NOMBRE QUELCONQUE DE FICHIER EN FORMAT FASTRAND, ADRESSABLE
# . PAR SECTEUR DE 28 MOTS (F,F4,F17,F2), A L'EXCLUSION DES FICHIERS
# . EN FORMAT DRUM (D) DONT L'EXTENSION PEUT-ETRE RENDUE DIFFICILE EN
# . EN RAISON DES CONTINGENCES DE LA MULTIPROGRAMATION
# . LES FICHIERS TRAITES PAR LECRAN SONT ADRESSABLE PAR MOT ET DE
# . FACON ALEATOIRE. LECRAN UTILISE UN POOL DE BUFFERS, SITUE DANS
# . UNE ZONE DE MEMOIRE QUI LUI EST RESERVEE A SON ACTIVATION ET
# . RELACHEE A SA DESACTIVATION         DANS LA MESURE OU CETTE RESERVAT
# . CORRECTE LECRAN PERMET DE MINIMISER LE NOMBRE D'ENTREE-SORTIE
# . NECESSAIRE AU TRAITEMENT DES FICHIERS UTILISES.
# . LE SOUS-PROGRAMME LECRAN FAIT APPEL AU SOUS-PROGRAMME CHARG QUI
# . JOIND EGALEMENT SUR CETTE BANDE
# . . MOLLE JEAN-PIERRE
# . . TEL : 01-90-11 POSTE : 84-72
#ASM   . CARTE ASM POUR ASSEMBLAGE DE LECRAN. CETTE CARTE DOIT ETRE
# . REMPLACEE PAR L"UTILISATEUR EN PRECISANT LES DIFFERENT CHAMPS DE
# . LA CARTE
        AXR$     .
MAXIO   EQU      8                     . MAXIO=(2,4,6,8)
BL      EQU      8                     .
MT      EQU      3                     .
NBMIN   EQU      2                      .
VAR     EQU      0777                  . POUR VALEURS NON DEFINIES
                                       . A L ASSEMBLAGE
P       PROC                           .
IOR*    NAME                           .
        ER       IOW$                  .
        GO       STOP                  .
WIO*    NAME                           .
STOP*   NAME                           .
        END                            .
$(2)    .
ECRAN$*    RES    1
KLENKX    RES   1
KLENKET   RES   1
PRO     +        BL,BL                 .
FSE     +        BL,VAR                .
DSA6    DS       A6,SA6                .
JRA     J        RACT                  .
LA2W    L        A2,WRITE              .
JASG    J        ASG                   .
LA5F    L        A5,FAP                .
JSP     J        DSTOP                 .
JRD     J        RDEC                  .
JER6    J        ER6                   .
BRANCH  +        REGUL,RET             9
F       FORM     4,16,16               .
KOUNT   F        8-MAXIO/2,0,0         .
WRITE   +        01000,0               .
FRD     +        02000,0               .
INC     +        1*/32                 .
INCA    +        1*/32+1*/16           .
FAP     'E$CRAN'                       .
SPACES  +        '      '              .
        +        0                     .
        +        0                     .
        +        0                     .
        +        0                     .
        +        0                     .
        +        0                     .
        +        0                     .
GX11    +        0                     .
SX11    +        0                     9
SA6     +        0                     .
        +        0                     .
SA8     +        0                     .
        +        0                     .
SA10    +        0                     .
BCT     +        VAR,VAR               9
BCQ     +        VAR,VAR               .
DATC    .
I       DO       3 , + 0               .
ASF     '@ASG,T E$CRAN,F///128 '
MR1     '(L)ECRAN NOMBRE DE PARAMETRES ILLEGAL'
PKR1    +        0200+$-MR1,MR1        .
MR2     '(L)ECRAN ADRESSE FICHIER NULLE OU NEGATIVE'
PKR2    +        0200+$-MR2,MR2        .
MR3     '(L)ECRAN ERREUR IO'           .
PKR3    +        0200+$-MR3,MR3        .
MR4      '(L)ECRAN PROBLEME ASSIGNATION FICHIER E$CRAN  STATUS='
STA     +        0                     .
PKR4    +        0200+$-MR4,MR4        .
MR5     '(L)ECRAN SUPPORT FICHIER E$CRAN NON FORMATTE FASTRAND' .
PKR5    +        0200+$-MR5,MR5        .
MR6     '(L)ECRAN UTILISATION SANS ACTIVATION PREALABLE' .
PKR6    +        0200+$-MR6,MR6
MR8      'ATCRAN RAPPORT TAILLE PISTE/TAILLE BUFFER ILLEGAL (1,2,4,8)' .
PKR8    +        0200+$-MR8,MR8
MR9     'ATCRAN NOMBRE DE BUFFER PLUS PETIT QUE 2'
PKR9    +        0200+$-MR9,MR9
SNAP    +        'DUMPIO'              .
       +         8,VAR                 .
        +        0                     .
$(1)    .
RSCRAN* .
         TNZ       F2FTN$
         J           $+7
         SX        X11,KLENKX
         LMJ       X11,CHARG  .  APPEL DU S.P. DE TRANSFERT D'ARGUMENTS
         LX        X11,KLENKX
         LA,H1     A4,KLENKX   .  SEQUENCE DE RETOUR AU FTN
         JZ        A4,0,X11
         LIJ       X11,0,X11
        TNZ,H1   2,X11                 .
        TNZ,H1   3,X11                 .
        J        ER1                   .
        DL       A0,0,X11              9
        L        A1,0,A1               9
        DS       A0,PARC               .
        L        A0,2,X11              .
        S        A0,PARC+2             .
        S        X11,GX11              .
        LMJ      X11,ATCRAN+8            .
PARC    +        0                     .
        +        0                     .
        +        0                     .
        L        X11,GX11              .
        J         3,X11
RACT    .
        S        X11,SX11              .
        LMJ      X11,DECRAN+8            .
        L        X11,SX11              .
        J        ATC                   .
ATCRAN*
         TNZ       F2FTN$
         J           $+7
         SX        X11,KLENKX
         LMJ       X11,CHARG  .  APPEL DU S.P. DE TRANSFERT D'ARGUMENTS
         LX        X11,KLENKX
         LA,H1     A4,KLENKX   .  SEQUENCE DE RETOUR AU FTN
         JZ        A4,0,X11
         LIJ       X11,0,X11
        TNZ,H1   2,X11                 .
        TNZ,H1   3,X11                 .
          J     ER1                     .
ATC      .
        DS       A6,SA6                . J RACT (IF ACTIVE)
        DL       A0,DSA6               .
        S        A0,ENT                .
        S        A1,ATC                .
        DL       A0,LA2W               .
        S        A0,DECRAN+8             .
        S        A1,MOVE               .
          L               A0,,X11
          L               A0,,A0
        S        A0,DATC               .
        LSC      A1,A0                 .
        LSSL     A1,2                  .
        JNZ      A1,ER8                .
        L,U      A0,34                 .
        AN       A0,A2                 .
        JN       A0,ER8                .
        TG,U     A0,MT+1
        J        ER8                   .
          L               A1,2,X11
          L               A1,,A1
        S        A1,DATC+2             .
        L,U      A3,1792               .
        SSL      A3,0,A0               .
        AU,U     A3,BL                 .
        DSL      A1,36                 .
        DI       A1,A4                 .
        TLE,U    A1,NBMIN              .
        J        ER9                   .
        L        A5,BRANCH             .
        TG,U     A1,MAXIO+1            .
        SSC      A5,18                 .
        S,H2     A5,NWR                .
        S,H2     A5,MOD                .
        L,U      A5,BL                 .
        MSI      A5,A1                 .
        L,U      A2,6                   .
        AN       A2,A0                 .
         S,H2  A2,COM2                 .
        L,U      A2,1*/6               .
        SSL      A2,0,A0               .
         S,H2  A2,RAD1                 .
        S,H2     A1,LOOP               .
        S,H2     A3,COM1               .
        S,H2     A3,GET1               .
        S,H2     A3,PREP1              .
         S,H2  A3,RETI                 .
        AN,U     A1,1                  .
        S,H2     A1,DCB                9
        S,H2     A1,DCA                .
        L        A2,FRD                .
         LSSL  A3,18                   .
        LXM      A3,1,X11              .
        S,H2     A3,DATC+1             .
        ANU,U    A3,BL                 .
        S,H2     A4,FSE                .
        LN,U     A4,1                  .
        L,U      A0,0,A3               .
        LXI,U    A0,BL                 .
        A        A3,A5                 .
         S,H2  A0,BCT                  .
        S,H2     A0,BCQ                .
         L,U   A5,0,A0                 .
        AN,U     A5,BL                 .
        LSSL     A5,18                 .
        A,U      A5,BL,A0              .
        L        A6,SPACES             .
        SZ       A7                    .
BCL.
        DS       A6,1,A0               .
        DS       A2,3,A0               .
        DS       A4,5,*A0
        SZ       7,A0                  .
        AH       A5,PRO                .
         NOP   0,0,*A3                 .
        JGD      A1,BCL                .
        AN,U     A0,BL                 .
         S,H1  A0,BCT                  .
        S,H1     A0,BCQ                .
        L,H2     A1,BCT                .
        SZ,H1    6,A1                  .
        SZ,H2    6,A0                  .
        AN,U     A3,1                  .
        SZ       0,A3                  .
        L        A0,JSP                .
        TZ,U     ECRAN$                .
        S        A0,ECRAN$             .
        DL       A6,SA6                .
        J         3,X11
ECRAN*  .
         TNZ       F2FTN$
         J           $+7
         SX        X11,KLENKX
         LMJ       X11,CHARG  .  APPEL DU S.P. DE TRANSFERT D'ARGUMENTS
         LX        X11,KLENKX
         LA,H1     A4,KLENKX   .  SEQUENCE DE RETOUR AU FTN
         JZ        A4,0,X11
         LIJ       X11,0,X11
        DS       A8,SA8                .
        L,XU     A9,0,*0               .
        J        ENT                   .
LECRAN*
         TNZ       F2FTN$
         J           $+7
         SX        X11,KLENKX
         LMJ       X11,CHARG  .  APPEL DU S.P. DE TRANSFERT D'ARGUMENTS
         LX        X11,KLENKX
         LA,H1     A4,KLENKX   .  SEQUENCE DE RETOUR AU FTN
         JZ        A4,0,X11
         LIJ       X11,0,X11
        DS       A8,SA8                .
        SZ       A9                    .
ENT
        J        ER6                    @DS A6,SA6 (IF ACTIVE)
        S        A10,SA10              .
        L        A10,KOUNT             .
        TZ,H1    3,X11                 .
        J        TA                    .
        TNZ,H1   4,X11                 .
        J        ER1                   .
          SX              X11,KLENKET
          LX              X11,,X11
          LA              A5,,X11
          LX              X11,KLENKET
        A,U      X11,1                 .
        AND,U    A5,*0170000,*0        .
        JNZ      A6,COM                9
        L        A3,A5                 9
        L        A5,SPACES             .
        DSL      A3,36                 .
        TG,U     A4,10                 .
        DI,U     A3,10                 .
        A,U      A4,'0'                .
        DSL      A4,6                  .
        JNZ      A3,$-5                .
        J        COM                   .
TA      .
        TZ,H1    2,X11                 .
        J        ER1                   .
MOVE    J        ASG                   . L  A5,FAP
COM     .
          SX              X11,KLENKET
          LX              X11,,X11
          LA              A7,,X11
          LX              X11,KLENKET
         AN,U  A7,1                    .
         JN    A7,ER2                  .
        L        A3,1,X11              .
        LXI,U    A3,1                  .
          SX              X11,KLENKET
          LX              X11,2,X11
          LA              A6,,X11
          LX              X11,KLENKET
        DSL      A7,36                 .
COM1.
        DI,U     A7,VAR                .
COM2     .
        LSSL     A7,VAR                .
LOOP    .
        L,U      R1,VAR                .
        L        A0,FSE                .
        SE       A7,BL+5,*A0           .
        J        NOT                   .
        TE       A5,0,A0               .
        J        $-3                   .
        LXI,U    A0,0                  .
        J        ELU                   .
NOT     .
        JN       A6,RET                .
        TNZ,H2   BCQ                   .
        JZ       A6,RET                .
        L,H1     A0,BCT                .
        WIO                            .
        L,S1     A1,3,A0               .
        JZ       A1,GET                .
        TE,U     A1,5                  .
        J        ER3                   .
GET     .
        S        A5,0,A0               .
        S        A7,5,A0               .
        L,U      A2,020                .
        S,T1     A2,3,A0               .
        JP       A9,IO                 .
        JNZ      A8,IO                 .
GET1.
        TG,U     A6,VAR                .
        J        ELU                   .
IO      .
        IOR                            .
        A,U      A10,1                 .
ELU     .
        L,H2     A2,6,A0               .
        JN       A6,CHAR               .
        TNE,H2   A0,BCQ                .
        S,H2     A2,BCQ                .
        TNE,H2   A0,BCT                .
        J        PREP                  .
        L,H1     A1,6,A0               .
        S,H2     A2,6,A1               .
        TNZ      A2                    .
        L,U      A2,BCT-6              .
        S,H1     A1,6,A2               .
        L,H2     A1,BCT                .
        S,H1     A0,6,A1               .
        S,H2     A0,BCT                .
        S        A1,6,A0               .
PREP    .
        L,H1     A0,BCT                .
        L        A1,3,A0               .
        TE       A1,WRITE              .
        J        NWR                   .
        IOR                            .
        A,U      A10,*0                .
NWR     .
        JN       A6,VAR                .
        L,H2     A0,BCT                .
MOD     .
        JZ       A6,VAR                .
        L,H2     A1,4,A0               .
        A        A1,A8                 .
        LXI,U    A1,1                  .
PREP1
        AN,U     A8,VAR                .
        LN       A8,A8                 .
        TG       A8,A6                 .
        L        A8,A6                 .
        AN       A6,A8                 .
        WIO                            .
        L,S1     A2,3,A0               .
        JZ       A2,GO                 .
        TE,U     A2,05                 .
        J        ER3                   .
        SZ,S1    3,A0                  .
        L,H2     A2,4,A0               .
        LXI,U    A2,1                  .
        SZ       A4                    .
        L,U      A0,A4                 .
RETI
        L,U      R1,VAR                .
        BT       A2,0,*A0              .
        L,H2     A0,BCT                .
GO      .
        L        R1,A8                 .
        JP       A9,READ               .
        BT       A1,0,*A3              .
        L        A1,WRITE              .
        S        A1,3,A0               .
        J        READ+1                .
READ    .
        BT       A3,0,*A1              .
RAD1     .
        A,U      A7,VAR                .
        SZ       A8                    .
        JNZ      A6,LOOP               .
RET     .
        S        A10,KOUNT             .
        DL       A6,SA6                .
        DL       A8,SA8                .
        L        A10,SA10              .
        J         3,X11
CHAR    .
         TNE,H2  A0,BCQ                .
        J        RET                   .
        JZ       A2,DRN                .
        L,H1     A1,6,A0               .
        S,H1     A1,6,A2               .
        TNZ      A1                    .
        L,U      A1,BCT-6              .
        S,H2     A2,6,A1               .
        L,H2     A2,BCQ                .
        S        A2,6,A0               .
        TNZ      A2                    .
        L,U      A2,BCT-6              .
        L,H1     A1,6,A2               .
        S,H1     A0,6,A2               .
        S,H2     A0,BCQ                .
        S,H1     A1,6,A0               .
        TNZ      A1                    .
        L,U      A1,BCT-6              .
        S,H2     A0,6,A1               .
        J        PREP+1                .
DRN     .
        TNZ,H2   BCQ                   .
         S,H2    A0,BCQ                .
        J        RET                   .
REGUL   .
        TP       3,A0                  .
        A        A10,INC               .
        JP       A10,RET               .
        L,H1     A1,BCQ                .
        DSC      A0,36                 .
        S,H1     A1,BCQ                .
        WIO                            .
        LSSL     A10,4                 .
        A,U      A10,8-MAXIO/2         .
        SSC      A10,4                 .
        J        RET                   .
ASG     .
        L        A0,LA5F               .
        S        A0,MOVE               .
        L,U      A0,FAP                .
        ER       FACIL$                .
        TNZ      FAP+2                 .
        J        CSF                   .
        L,S1     A0,FAP+6              .
        TLE,U    A0,030                .
        J        $+3                   .
        TLE,U    A0,037+1              .
        J        MOVE                  .
        L        A0,PKR5               .
        J        ERR                   .
CSF     .
        L,U      A0,ASF                .
        ER       CSF$                  .
        JZ       A0,MOVE               .
        S        A0,STA                .
        L        A0,PKR4               .
        J        ERR                   .
DECRAN*
         TNZ       F2FTN$
         J           $+7
         SX        X11,KLENKX
         LMJ       X11,CHARG  .  APPEL DU S.P. DE TRANSFERT D'ARGUMENTS
         LX        X11,KLENKX
         LA,H1     A4,KLENKX   .  SEQUENCE DE RETOUR AU FTN
         JZ        A4,0,X11
         LIJ       X11,0,X11
        J        RDEC                  . L A2,WRITE
        L        A3,KOUNT              .
        DL       A0,JRD                .
        S        A0,DECRAN+8             .
        S        A1,ENT                .
        DL       A0,FSE                .
        S        A1,ATC                .
DCA     .
        L,U      A4,VAR                .
AGAIN   .
        TE       A2,BL+3,*A0           .
        J        BOM                   .
        IOR                            .
        A        A3,INCA               .
         JP      A3,BOM                .
        L,H1     A1,BCQ                .
        DSC      A0,36                 .
        S,H1     A1,BCQ                .
        WIO      .
        LSSL     A3,4                  .
        A,U      A3,8-MAXIO/2          .
        SSC      A3,4                  .
        DSC      A0,36                 .
BOM     .
        JGD      A4,AGAIN              .
        L        A0,FSE                .
DCB     .
        L,U      A4,VAR                .
REP     .
        WIO      BL                    .
        L,S1     A2,BL+3,*A0           .
        JZ       A2,OK                 .
        TE,U     A2,5                  .
        J        ER3                   .
OK      .
        JGD      A4,REP                .
        S        A3,KOUNT              .
TERM    .
        LSSL     A3,4                  .
        DSL      A3,20                 .
        SSL      A4,20                 .
        LXI,U    X11,1                 .
        TZ,H1   0,X11                 .
            J         $+6
            SX              X11,KLENKET
            LX              X11,,X11
            SA              A4,,X11
            LX              X11,KLENKET
            NOP             ,,*X11
        TZ,H1   0,X11                 .
            J         $+6
            SX              X11,KLENKET
            LX              X11,,X11
            SA              A3,,X11
            LX              X11,KLENKET
            NOP             ,,*X11
        TZ,H1    0,X11                 .
        J        STZ                   .
        DL       A0,DATC               .
            SX              X11,KLENKET
            LX              X11,,X11
            SA              A0,,X11
            LX              X11,KLENKET
            NOP             ,,*X11
        TZ,H1   0,X11                 .
            J         $+6
            SX              X11,KLENKET
            LX              X11,,X11
            SA              A1,,X11
            LX              X11,KLENKET
            NOP             ,,*X11
        L        A0,DATC+2
        TZ,H1   0,X11                 .
            J         $+6
            SX              X11,KLENKET
            LX              X11,,X11
            SA              A0,,X11
            LX              X11,KLENKET
            NOP             ,,*X11
        TNZ,H1   0,X11                 .
        J        ER1                   .
STZ              .
        L,U      A0,RDEC               .
        TZ       DATC+2
        TE,H2    A0,DECRAN+8             .
        J         0,X11
        SZ       DATC                  9
        SZ       DATC+1                .
        SZ       DATC+2                .
        J         0,X11
TSCRAN*          .
         TNZ       F2FTN$
         J           $+7
         SX        X11,KLENKX
         LMJ       X11,CHARG  .  APPEL DU S.P. DE TRANSFERT D'ARGUMENTS
         LX        X11,KLENKX
         LA,H1     A4,KLENKX   .  SEQUENCE DE RETOUR AU FTN
         JZ        A4,0,X11
         LIJ       X11,0,X11
RDEC    .
        L        A3,KOUNT              .
        J        TERM                  .
DSTOP   .
DSTOP   LMJ      X11,DECRAN+8
        J        ECRAN$+1              .
ER1     .
        L        A0,PKR1               .
        J        ERR                   .
ER3     .
        S,H2     A0,SNAP+1             .
        L,U      A0,SNAP               .
        ER       SNAP$                 .
        L        A0,PKR3               .
        J        ERR                   .
ER6
         L       A0,PKR6               .
        J        ERR                    .
ER8
        L        A0,PKR8               .
        J        ERR                    .
ER9
         L       A0,PKR9               .
        J        ERR                    .
ER2.
          L       A0,PKR2               .
          J     ERR
ERR     .
        ER       PRINT$                .
        ER       ERR$                  .
     END     .
