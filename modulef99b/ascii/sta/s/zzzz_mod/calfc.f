         SUBROUTINE CALFC(I,X,Y,Z,F)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNE DES FONCTIONS COURBES ET SURFACES COURBES SUR LEQUEL LE
C  ---   MAILLAGE SERA PROJETE.
C        REMPLACE FFRONT TROP RESTRICTIF (LIGNE COURBE SEULEMENT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : D LEROY IRIA
C ....................................................................
      DIMENSION F(*)
   10 FORMAT(' LE SOUS PROGRAMME CALFC DOIT ETRE ECRIT AVANT L APPEL',/,
     +      ' DU MODULE APNOPO OU COMACO SI UNE LIGNE OU UNE SURFACE',/,
     +       ' EST COURBE. IL GENERALISE LA FONCTION FFRONT.',/,
     +       ' CF. DESCRIPTION DANS LE MEMBRE CALFC OU BROCHURE COMACO')
      WRITE (IINFO('I'),10)
C EXEMPLE : SOIT
C         NFC = NBSC + NBLC ( NB. SURFACE COURBE + NB LIGNES COURBES)
C
C         GO TO ( N1 , ... ,NFC ),I
C N1      F(1) = EQUATION DE LA PREMIERE SURFACE COURBE
C         RETURN
C         .........
C NBSC    F(1) = EQUATION DE LA NBSC-EME SURFACE COURBE
C         RETURN
C
C NBSC+1  F(1) = 1-ERE EQUATION DECRIVANT LA 1-ERE LIGNE COURBE
C         F(2) = 2-EME EQUATION DECRIVANT LA 1-ERE LIGNE COURBE
C         F(3) = DERIVEE DE F(1) PAR RAPPORT A X
C         F(4) =            F(2)          '
C         F(5) =            F(1)          '    Y
C         F(6) =            F(2)          '
C         F(7) =            F(1)          '    Z
C         F(8) =            F(2)          '
C         RETURN
C         .............
C NFC     F(1) = 1-ERE EQUATION DECRIVANT LA NBLC-EME LIGNE COURBE
C         ......
C         RETURN
          CALL ARRET(85)
          END
