      SUBROUTINE CNVMA4
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   HELP MAILLAGE 3D : ( APNOP3 , CNVAP3 , AAAPNOP3 )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 OUINON
      LOGICAL ITEST,ISORT
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
C
      WRITE (IMPRIM,100)
      WRITE (IMPRIM,110)
      WRITE (IMPRIM,120)
      WRITE (IMPRIM,130)
    1 WRITE (IMPRIM,195)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( ITEST ) THEN
         WRITE (IMPRIM,140)
         WRITE (IMPRIM,150)
      END IF
      WRITE (IMPRIM,200)
C
C 100 FORMAT(/' * * * * * * HELP: 3D MESH * * * * * * '/)               #GB
C 110 FORMAT(/' METHODOLOGY :'/                                         #GB
C    +        ' ------------  '//                                       #GB
C    + ' >> A COMPLEX DOMAIN IS CUT UP INTO ''WELL ADAPTED'' ',         #GB
C    + ' SUB-DOMAINS'/                                                  #GB
C    + ' >> EACH SUB-DOMAIN IS MESHED SEPERATELY BY THE ',              #GB
C    + 'APPROPRIATE MESH'/                                              #GB
C    + ' >> THE SUB-DOMAINS ARE THEN ''GLUED'' BACK TOGETHER')          #GB
C 120 FORMAT(' >> WE GENERATE SIMPLE 3D MESHES HERE'/                   #GB
C    +       '    OR MANIPULATE EXISTING MESHES AFTER',                 #GB
C    +       ' INTRODUCTION INTO CENTRAL MEMORY')                       #GB
C 130 FORMAT(' >> EACH SUB-DOMAIN HAS A SUB-DOMAIN NUMBER',             #GB
C    + ' ( 1 TO ... ) , TO : '/                                         #GB
C    +       '                          ---------- ------'/             #GB
C    + '    --> DESCRIBE THE MATERIAL CHARACTERISTICS'/                 #GB
C    + '    --> DESCRIBE THE FORCES CORRES. TO EACH MATERIAL'/          #GB
C    + ' >> POINTS EDGES FACES HAVE A REFERENCE NUMBER '/               #GB
C    + ' ( 1 TO ... ) , TO :          --------- ------'/                #GB
C    + '    --> PERFORM THE MAPPING ( F(X,Y) )'/                        #GB
C    + '    --> IMPOSE THE BOUNDARY CONDITIONS ( DIRICHLET ... )'/      #GB
C    + '    --> DESCRIBE THE FORCES ( OU FLUX ... ) ON THE BOUNDARIES') #GB
C 140 FORMAT(/' >> EACH SUB-DOMAIN ( OR DATA STRUCTURE NOPO ) ',        #GB
C    +  'IS : '/                                                        #GB
C    + ' LOCATED IN CENTRAL MEMORY BY LEVEL NUMBER '/                   #GB
C    + ' SAVED ( ON REQUEST )ON FILE DEFINED BY ITS NAME'/              #GB
C    + '    --> LEVEL ( CENTRAL MEMORY ) <==> FILE NAME'/               #GB
C    + '        ------ ( 0 TO 35 )            --------- ( 1',           #GB
C    + ' TO 80 CHARACTERS )')                                           #GB
C 150 FORMAT(/' >> TASKS ARE ACTIVATED BY KEYWORD'/                     #GB
C    +  ' >> THE LIST OF KEYWORDS AND THEIR FUNCTIONS ARE OBTAINED',    #GB
C    +  'BY TYPING ''MENU'' OR ''?'' '/)                                #GB
C 195 FORMAT(' -- MORE HELP (YES-NO) ? ')                               #GB
C 200 FORMAT(/' * * * * * * END : HELP 3D MESH * * * * * * '/)          #GB
C
  100 FORMAT(/' * * * * * * HELP MAILLAGE 3D * * * * * * '/)            #F
  110 FORMAT(/' METHODOLOGIE :'/                                        #F
     +        ' ------------  '//                                       #F
     + ' >> UNE PIECE COMPLEXE EST DECOUPEE EN MORCEAUX ''SIMPLES'''/   #F
     + ' >> CHAQUE MORCEAU EST MAILLE SEPAREMENT PAR LE MAILLEUR ',     #F
     + 'APPROPRIE'/                                                     #F
     + ' >> LES MORCEAUX SONT ENSUITE RECOLLES ENSEMBLE')               #F
  120 FORMAT(' >> ICI ON GENERE DES MAILLAGES 3D SIMPLES '/             #F
     +       '    OU ON MANIPULE DES MAILLAGES EXISTANTS APRES',        #F
     +       ' INTRODUCTION EN MEMOIRE CENTRALE')                       #F
  130 FORMAT(' >> CHAQUE MORCEAU A UN NUMERO DE SOUS-DOMAINE',          #F
     + ' ( 1 A ... ) , IL SERT A : '/                                   #F
     + '                        ------ -- ------------'/                #F
     + '    --> DONNER LES CARACTERISTIQUES DES MATERIAUX'/             #F
     + '    --> DONNER LES EFFORTS DANS CHAQUE MATERIAU'/               #F
     + ' >> POINTS ARETES FACES ONT UN NUMERO DE REFERENCE '/           #F
     + ' ( 1 A ... ) , IL SERT A :     ------ -- ---------'/            #F
     + '    --> FAIRE DES PROJECTIONS ( F(X,Y) )'/                      #F
     + '    --> REALISER LES BLOCAGES ( DIRICHLET ... )'/               #F
     + '    --> DONNER LES EFFORTS ( OU FLUX ... ) SUR LES FRONTIERES') #F
  140 FORMAT(/' >> CHAQUE MORCEAU ( OU STRUCTURE DE DONNEES NOPO ) ',   #F
     +  'EST : '/                                                       #F
     + ' REPERE EN MEMOIRE CENTRALE PAR SON NIVEAU '/                   #F
     + ' SAUVE ( A LA DEMANDE ) SUR UN FICHIER DEFINI PAR SON NOM'/     #F
     + '    --> NIVEAU ( MEMOIRE CENTRALE ) <==> NOM DE FICHIER'/       #F
     + '        ------ ( DE 0 A 35 )             --- ( 1 A 80 CARA',    #F
     + 'CTERES )')                                                      #F
  150 FORMAT(/' >> LES TACHES SONT ACTIVEES PAR MOT-CLE'/               #F
     +  ' >> LA LISTE DES MOTS CLES ET LEUR FONCTION SONT OBTENUES',    #F
     +  ' EN TAPANT ''MENU'' OU ''?'' '/)                               #F
  195 FORMAT(' -- VOULEZ VOUS LA SUITE DES CONSEILS (OUI-NON) ? ')      #F
  200 FORMAT(/' * * * * * * FIN : HELP MAILLAGE 3D * * * * * * '/)      #F
C
      END
