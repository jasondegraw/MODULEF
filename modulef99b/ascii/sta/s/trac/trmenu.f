      SUBROUTINE TRMENU(DESSIN,CHOIX)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : IMPRIMER LE HELP DU MENU GRAPHIQUE POUR DESSIN
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : A. GOLGOLAB , P.L. GEORGE
C     .......................................................
      CHARACTER*10 DESSIN
      INTEGER CHOIX 
C
 1000 FORMAT(' %% WARNING TRMENU : PAS DE HELP POUR ',A10)              #F
  100 FORMAT(' 0 : FINIR'/' 1 : CONTINUER  ==> RETOUR MENU GENERAL')    #F
  110 FORMAT(' 2 : VUE SUIVANTE'/' 3 : VUE PRECEDENTE'/                 #F
     +       ' 4 : RAFRAICHIR')                                         #F
  111 FORMAT(' 4 : RAFRAICHIR')                                         #F
  112 FORMAT(' 5 : STOP')                                               #F
  120 FORMAT(' 5 : ZOOM AVANT EN CLIQUANT')                             #F
  121 FORMAT(' M : ZOOM AVANT MANUEL')                                  #F
  130 FORMAT(' 6 : ZOOM ARRIERE')                                       #F
  140 FORMAT(' D : ROTATION VERS LA DROITE'/                            #F
     +       ' G : ROTATION VERS LA GAUCHE'/                            #F
     +       ' H : ROTATION VERS LE HAUT'/ ' B : ROTATION VERS LE BAS'/ #F
     +       ' + : ON SE RAPPROCHE'/' - : ON S''ELOIGNE')               #F
  150 FORMAT(' 7 : BOUGER LE POINT DESIGNE')                            #F
  160 FORMAT(' 8 : DECLENCHER UN SOFTCOPIE')                            #F
  170 FORMAT(' 9 : DECLENCHER UN HARDCOPIE')                            #F
  180 FORMAT(' 6 : DEFINIR UNE SECTION')                                #F
  190 FORMAT(' 7 : VALEUR SUR LA CONSOLE EN CLIQUANT UN POINT'/         #F
     +       ' S : IDEM + VALEUR SUR LE DESSIN'/                        #F
     +       ' F : IDEM + COULEUR DIFFERENTE'/                          #F
     +       ' X : IDEM + COULEUR DIFFERENTE'/                          #F
     +       ' A : ANNULATION DERNIERE DESIGNATION'/                    #F
     +       ' Z : ANNULATION DE TOUTES LES DESIGNATIONS'/              #F
     +       ' W : NUMERO DE L''ISOVALEUR')                             #F
  200 FORMAT(' 7 : VALEUR SUR LA CONSOLE EN CLIQUANT UN POINT'/         #F
     +       ' X : IDEM + CREATION D''UNE FLECHE QUI S''AFFICHE'/       #F
     +       ' A : ANNULATION DERNIERE FLECHE AJOUTEE'/                 #F
     +       ' Z : ANNULATION DE TOUTES LES FLECHES AJOUTEES')          #F
  210 FORMAT(' 7 : DEFINITION D''UNE DROITE DE COUPE')                  #F
  220 FORMAT(' 0 : FIN DES COUPES'/' 1 : REDESSIN DU MAILLAGE'/         #F
     +       ' 4 : RAFRAICHIR'/' 5 : FINIR')                            #F
  230 FORMAT(' C : COORDONNEES DU POINT CLIQUE')                        #F
  240 FORMAT(' P : INTRODUCTION DU PLAN DE COUPE PAR POINTAGE DIRECT'/  #F
     +       ' T : PLAN DE COUPE PAR LES COORDONNEES DE 3 POINTS'/      #F
     +       ' E : PLAN DE COUPE DONNE PAR SON EQUATION'/               #F
     +       ' Q : ANNULER LA COUPE EN COURS')                          #F
  250 FORMAT(' 7 : COORDONNEES DU POINT CLIQUE')                        #F
C
C1000 FORMAT(' %% WARNING TRMENU : NO HELP FOR ',A10)                   #GB
C 100 FORMAT(' 0 : FINIR'/' 1 : CONTINUER  ==> RETOUR MENU GENERAL')    #GB
C 110 FORMAT(' 2 : VUE SUIVANTE'/' 3 : VUE PRECEDENTE'/                 #GB
C    +       ' 4 : RAFRAICHIR')                                         #GB
C 111 FORMAT(' 4 : RAFRAICHIR')                                         #GB
C 112 FORMAT(' 5 : STOP')                                               #GB
C 120 FORMAT(' 5 : ZOOM AVANT EN CLIQUANT')                             #GB
C 121 FORMAT(' M : ZOOM AVANT MANUEL')                                  #GB
C 130 FORMAT(' 6 : ZOOM ARRIERE')                                       #GB
C 140 FORMAT(' D : ROTATION VERS LA DROITE'/                            #GB
C    +       ' G : ROTATION VERS LA GAUCHE'/                            #GB
C    +       ' H : ROTATION VERS LE HAUT'/ ' B : ROTATION VERS LE BAS'/ #GB
C    +       ' + : ON SE RAPPROCHE'/' - : ON S''ELOIGNE')               #GB
C 150 FORMAT(' 7 : BOUGER LE POINT DESIGNE')                            #GB
C 160 FORMAT(' 8 : DECLENCHER UN SOFTCOPIE')                            #GB
C 170 FORMAT(' 9 : DECLENCHER UN HARDCOPIE')                            #GB
C 180 FORMAT(' 6 : DEFINIR UNE SECTION')                                #GB
C 190 FORMAT(' 7 : VALEUR SUR LA CONSOLE EN CLIQUANT UN POINT'/         #GB
C    +       ' S : IDEM + VALEUR SUR LE DESSIN'/                        #GB
C    +       ' F : IDEM + COULEUR DIFFERENTE'/                          #GB
C    +       ' X : IDEM + COULEUR DIFFERENTE'/                          #GB
C    +       ' A : ANNULATION DERNIERE DESIGNATION'/                    #GB
C    +       ' Z : ANNULATION DE TOUTES LES DESIGNATIONS'/              #GB
C    +       ' W : NUMERO DE L''ISOVALEUR')                             #GB
C 200 FORMAT(' 7 : VALEUR SUR LA CONSOLE EN CLIQUANT UN POINT'/         #GB
C    +       ' X : IDEM + CREATION D''UNE FLECHE QUI S''AFFICHE'/       #GB
C    +       ' A : ANNULATION DERNIERE FLECHE AJOUTEE'/                 #GB
C    +       ' Z : ANNULATION DE TOUTES LES FLECHES AJOUTEES')          #GB
C 210 FORMAT(' 7 : DEFINITION D''UNE DROITE DE COUPE')                  #GB
C 220 FORMAT(' 0 : FIN DES COUPES'/' 1 : REDESSIN DU MAILLAGE'/         #GB
C    +       ' 4 : RAFRAICHIR'/' 5 : FINIR')                            #GB
C 230 FORMAT(' C : COORDONNEES DU POINT CLIQUE')                        #GB
C 240 FORMAT(' P : INTRODUCTION DU PLAN DE COUPE PAR POINTAGE DIRECT'/  #GB
C    +       ' T : PLAN DE COUPE PAR LES COORDONNEES DE 3 POINTS'/      #GB
C    +       ' E : PLAN DE COUPE DONNE PAR SON EQUATION'/               #GB
C    +       ' Q : ANNULER LA COUPE EN COURS')                          #GB
C 250 FORMAT(' 7 : COORDONNEES DU POINT CLIQUE')                        #GB
C
      IMPRIM = IINFO('IMPRIMANTE')
C
      IF ( DESSIN .EQ. 'TRNOXX 2D ' ) THEN
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120)
         WRITE (IMPRIM,121) 
         WRITE (IMPRIM,130)
         IF ( CHOIX .EQ. 0 ) THEN 
            WRITE (IMPRIM,150)  
         END IF
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE IF ( DESSIN .EQ. 'TRMCXX 2D ' ) THEN
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120)
         WRITE (IMPRIM,121) 
         WRITE (IMPRIM,130) 
         IF ( ABS(CHOIX) .EQ. 2 ) THEN 
            WRITE (IMPRIM,190)
         ELSE IF ( ABS(CHOIX) .EQ. 3 ) THEN
            WRITE (IMPRIM,200)
         ELSE IF ( ABS(CHOIX) .EQ. 4 ) THEN
            WRITE (IMPRIM,210)
         END IF
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE IF ( DESSIN .EQ. 'TRMCXX CO ' ) THEN
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,111)
         WRITE (IMPRIM,112) 
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE IF ( DESSIN .EQ. 'TRFLUX 2D ' ) THEN
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120)
         WRITE (IMPRIM,121) 
         WRITE (IMPRIM,130)
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE IF ( DESSIN .EQ. 'TRSTXX 2D ' ) THEN
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120)
         WRITE (IMPRIM,121) 
         WRITE (IMPRIM,130)
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE IF ( DESSIN .EQ. 'TRNOXX 3D ' ) THEN 
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120)
         WRITE (IMPRIM,130)
         WRITE (IMPRIM,180)
         WRITE (IMPRIM,140)
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE IF ( DESSIN .EQ. 'TRC3XX 3D ' ) THEN 
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,240)
         WRITE (IMPRIM,120)
         WRITE (IMPRIM,230)
         WRITE (IMPRIM,140)
         IF ( CHOIX .GE. 20 ) THEN 
            WRITE (IMPRIM,190)  
         END IF
         IF ( CHOIX .EQ. 3 ) THEN 
            WRITE (IMPRIM,200)  
         END IF
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE IF ( DESSIN .EQ. 'TRACXX CO ' ) THEN
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120)
         WRITE (IMPRIM,130)
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE IF ( DESSIN .EQ. 'TRPOXX DA ' ) THEN
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120)
         WRITE (IMPRIM,121)
         WRITE (IMPRIM,130)
         WRITE (IMPRIM,250)
         WRITE (IMPRIM,160)
         WRITE (IMPRIM,170)
      ELSE 
         WRITE (IMPRIM,1000) DESSIN
      END IF
      END 
