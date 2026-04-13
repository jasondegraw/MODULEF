      SUBROUTINE CNVMA2
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   HELP MAILLAGE 2D : ( APNOPO , CNVAPN , AAAPNOPO , AACNVAPN )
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
C 100 FORMAT(/' * * * * * * HELP : 2D MESH * * * * * * '/)              #GB
C 110 FORMAT(' METHODOLOGY :'/                                          #GB
C    +        ' -----------  '/                                         #GB
C    + ' >> A COMPLEX DOMAIN IS CUT UP INTO ''WELL ADAPTED'' ',         #GB
C    + 'SUB-DOMAINS'/                                                   #GB
C    + ' >> EACH SUB-DOMAIN IS MESHED SEPARATELY FROM POINTS ',         #GB
C    + 'LOCATED ON ITS',                                                #GB
C    + ' BOUNDARY'/                                                     #GB
C    + '                                             --------'/         #GB
C    + ' >> THESE SUB-DOMAINS ARE THEN ''GLUED'' BACK TOGETHER '/       #GB
C    + ' >> THE CONTOUR IS DEFINED BY THE  CHARACTERISTIC POINTS'       #GB
C    +,' AND (OR) LINES'/                                               #GB
C    + '                                  --------------- ------'       #GB
C    +,'          -----'/                                               #GB
C    + ' >> EACH LINE IS DEFINED BY ITS END-POINTS ',                   #GB
C    + '( CHARAC. POINTS )'/                                            #GB
C    + '    AND THE DISTRIBUTION OF POINTS ')                           #GB
C 120 FORMAT(' >> THESE POINTS ARE :'/                                  #GB
C    + '    --> PREVIOUSLY DEFINED ( CHARAC. POINTS ) AND GIVEN',       #GB
C    + ' BY THEIR NUMBER'/                                              #GB
C    + '    --> GENERATED AUTOMATICALLY ON THE LINE BETWEEN ',          #GB
C    + 'ENDS-POINTS'/                                                   #GB
C    + '        THE LINE BEING STRAIGHT OR CURVED F(X,Y) = 0.'/         #GB
C    + '        -->   F(X,Y) : INTERPRETATION FUNCTION OR SUB. FFRONT ')#GB
C 130 FORMAT(' >> EACH SUB-DOMAIN HAS A SUB-DOMAIN NUMBER ',            #GB
C    +  '( 1 TO ... ) TO: '                                             #GB
C    +     / '                          ---------- ------'/             #GB
C    + '    --> DESCRIBE THE MATERIAL CHARACTERISTICS'/                 #GB
C    + '    --> DESCRIBE THE FORCES CORRES. TO EACH MATERIAL'/          #GB
C    + ' >> POINTS AND LINES ( THEIR POINTS AND EDGES ) HAVE A',        #GB
C    + ' REFERENCE NUMBER'/                                             #GB
C    + '    ( 1 TO ... ) , TO : ',T56,'--------- ------'/               #GB
C    + '    --> PERFORM THE MAPPING ( F(X,Y) )'/                        #GB
C    + '    --> IMPOSE BOUNDARY CONDITIONS ( DIRICHLET ... )'/          #GB
C    + '    --> ASCRIBE THE FORCES ( OR FLUX ... ) ON THE BOUNDARY')    #GB
C 140 FORMAT(/' >> EACH SUB-DOMAIN ( OR DATA STRUCTURE NOPO ) IS :'/    #GB
C    + '    LOCATED IN CENTRAL MEMORY BY LEVEL NUMBER ( 0 TO 35 )'/     #GB
C    + '    SAVED ( ON REQUEST ) ON FILE DEFINED BY ITS NAME'/          #GB
C    + '    --> LEVEL ( IN CORE ) <==> NAME OF A FILE'/                 #GB
C    + '        ----- ( 0 TO 35 )      ---- ( 1 TO 80 CHARACTERS )')    #GB
C 150 FORMAT(/' >> TASKS ARE ACTIVATED BY KEYWORD'/                     #GB
C    +  ' >> THE LIST OF KEYWORDS AND THEIR FUNCTIONS ARE OBTAINED',    #GB
C    +  ' BY TYPING ''MENU'' OR ''?'' '/)                               #GB
C 195 FORMAT(' -- MORE HELP (YES-NO) ? ')                               #GB
C 200 FORMAT(/' * * * * * * END : HELP 2D MESH * * * * * * '/)          #GB
C
  100 FORMAT(/' * * * * * * HELP MAILLAGE 2D * * * * * * '/)            #F
  110 FORMAT(/' METHODOLOGIE :'/                                        #F
     +        ' ------------  '//                                       #F
     + ' >> UNE PIECE COMPLEXE EST DECOUPEE EN MORCEAUX ''SIMPLES'''/   #F
     + ' >> CHAQUE MORCEAU EST MAILLE SEPAREMENT A PARTIR DE SON',      #F
     + ' CONTOUR'/ '                                            ',      #F
     + '             -------'/                                          #F
     + ' >> LES MORCEAUX SONT ENSUITE RECOLLES ENSEMBLE'/               #F
     + ' >> LE CONTOUR EST DEFINI PAR LES POINTS ET-OU LES LIGNES ',    #F
     + 'CARACTERISTIQUES'/                                              #F
     + '                                  ------           ------ ',    #F
     + '----------------'/                                              #F
     + ' >> CHAQUE LIGNE EST DEFINIE PAR SES EXTREMITES ( POINTS ',     #F
     + 'CARACTERISTIQUES ) '/'    ET UNE REPARTITION DE POINTS')        #F
  120 FORMAT(' >> CES POINTS SONT :'/                                   #F
     + '    --> DEJA DEFINIS ( POINTS CARACTERISTIQUES ) ET DONNES ',   #F
     + 'PAR LEUR NUMERO'/                                               #F
     + '        ---- -------'/                                          #F
     + '    --> GENERES SUR LA DROITE OU LA COURBE F(X,Y) = 0. ENTRE',  #F
     + ' LES EXTREMITES '/                                              #F
     + '        ------   F(X,Y) : FONCTION INTERPRETEE OU SP FFRONT ')  #F
  130 FORMAT(' >> CHAQUE MORCEAU A UN NUMERO DE SOUS-DOMAINE',          #F
     + ' ( 1 A ... ) , IL SERT A : '/                                   #F
     + '                        ------ -- ------------'/                #F
     + '    --> DONNER LES CARACTERISTIQUES DES MATERIAUX'/             #F
     + '    --> DONNER LES EFFORTS DANS CHAQUE MATERIAU'/               #F
     + ' >> POINTS ET LIGNES ( LEURS POINTS ET ARETES ) ONT UN',        #F
     + ' NUMERO DE REFERENCE '/                                         #F
     + ' ( 1 A ... ) , IL SERT A : ',T56,'------ -- ---------'/         #F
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
  200 FORMAT(/' * * * * * * FIN : HELP MAILLAGE 2D * * * * * * '/)      #F
C
      END
