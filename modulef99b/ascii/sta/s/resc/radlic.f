      SUBROUTINE RADLIC(M,CM,NFBDCL,NCLRL,NDSM,B,NZBDCL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     UTILITAIRE RADLIC
C                     -----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT:
C   ----
C       RETOURNER DANS LA BASE DES DEGRES DE LIBERTE INITIAUX
C       C-A-D AVANT PRISE EN COMPTE DES C.L EN RELATION LINEAIRE
C
C       VERSION COMPLEXE SIMPLE PRECISION
C
C   PARAMETRES D ENTREE:
C   --------------------
C       M,CM, SUPER-TABLEAU DE TRAVAIL
C       NFBDCL   NO DU SUPPORT DE LA S.D BDCL
C       NCLRL    NBRE DE C.L EN RELATION LINEAIRE
C       NDSM     NBRE DE SECONDS MEMBRES
C
C   PARAMETRE D ENTREE ET DE SORTIE:
C   -------------------------------
C       B TABLEAU(NDSM,NBRE TOTAL DE D.L) SECONDS MEMBRES
C         (COMPLEXE SIMPLE PRECISION)
C         TRAITE ICI COMME UN VECTEUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : TECHSONIC    1994      TEL : 93 74 94 71
C D'APRES     : RADLID  ( A.PERRONNET ,IRIA , VIDRASCU )
C ......................................................................
      COMPLEX S,SA,SB,CM,B
      DIMENSION B(*),M(*),CM(*),NZBDCL(3,0:6)
C
      IMPRIM = IINFO('I')
C
      IABCL2 = NZBDCL(2,2)
      NTYB   = M(IABCL2)
      CALL TYPMOT(NTYB,NBREMO)
      NCART  = M(IABCL2+1)
      NCLRL  = M(IABCL2+2)
      NOPFI  = M(IABCL2+3)
C
      IF ( NTYB .NE. 6 ) THEN
         WRITE(IMPRIM,110)
         CALL ARRET(110)
      END IF
C
      IF (NOPFI.EQ.1) THEN
         IF (NFBDCL.LE.0) THEN
C
C           ERREUR : NOPFI=1 ET PAS DE FICHIER NFBDCL
C
            WRITE (IMPRIM,100) NOPFI,NFBDCL
            CALL ARRET(100) 
         ENDIF
C
C        POSITIONNEMENT SUR LES ENREGISTREMENTS DE BCL5,BCL6
C
         NCAR = NCART + NCLRL
         DO 1 NC=1,NCAR
            READ(NFBDCL)
 1       CONTINUE
      ENDIF
C
      IA5    = NZBDCL(2,5)
      IA6    = NZBDCL(2,6)
      IABDC5 = IA5
      IABDC6 = IA6
C
C     BOUCLE SUR LES C.L EN R.L
C     -------------------------
C
      DO 6 NC=NCLRL,1,-1
         IF (NOPFI.EQ.1) THEN
            BACKSPACE NFBDCL
            READ(NFBDCL) LE,L5,(M(IABDC5-1+J),J=1,L5),
     +                      L6,(CM((M(IABDC6)-1)/NBREMO+J),J=1,L6)
            BACKSPACE NFBDCL
         ELSE
            IA5 = IABDC5
            IA6 = IABDC6
            DO 2 NN = 1,NC-1
               NTRL = M(IA5)
               IA5  = IA5+1+2*NTRL
               IA6  = IA6+(NTRL+1)*NBREMO
 2          CONTINUE
         ENDIF
         NTRL = M(IA5)
         SB   = CMPLX(0.,0.)
C
C        S VALEUR DU J-EME COEFFICIENT DE LA RELATION LINEAIRE
C        SB VALEUR DU PLUS GRAND COEFFICIENT  '         '
C        KMAX SON INDICE DANS LA R.L
C
C        BOUCLE SUR LES TERMES DE LA C.L
C
         DO 3 J=1,NTRL
            S = CABS(CM((IA6-1)/NBREMO  +J+1))
            IF (CABS(S).GT.CABS(SB)) THEN
               SB   = S
               KMAX = J
            ENDIF
 3       CONTINUE
C
C        NOMAX NO DU D.L DE COEFFICIENT MAX EN VALEUR ABSOLUE DE LA R.L
C
         SB = CM((IA6-1)/NBREMO+KMAX+1)
         NOMAX = NDL(M(IA5-1+2*KMAX))+M(IA5+2*KMAX)
         IBB   = (NOMAX-1)*NDSM
C
C        BOUCLE SUR LES SECONDS MEMBRES
C
         DO 5 IBN=1,NDSM
            SA = CMPLX(0.,0.)
C
C           BOUCLE SUR LES TERMES DE LA R.L
C
            DO 4 IA=1,NTRL
               IF (IA.NE.KMAX) THEN
                  S = CM((IA6-1)/NBREMO + IA+1)
                  J = IA5 + 2 * IA
C
C                 J NO-1 DU D.L DU IA-EME COEFFICIENT DE LA R.L
C
                  J = NDL(M(J-1)) + M(J) - 1
                  SA = SA+S*B(J*NDSM+IBN)
               ENDIF
 4          CONTINUE
            B(IBB+IBN) = (B(IBB+IBN)-SA)/SB
 5       CONTINUE
 6    CONTINUE
C100  FORMAT('%% ERROR RADLIC : BDCL STORAGE OPTION ='                  #GB
C    +,I15,' NO FICHIER=',I15,' MUST BE > 0'//)                         #GB
C110  FORMAT('%% ERROR RADLIC : TYPE',I6,'NOT IMPLEMENTED ')            #GB
 100  FORMAT('%% ERREUR RADLIC : OPTION DE STOCKAGE DE LA S.D BDCL='    #F
     +,I15,' NO FICHIER=',I15,' AU LIEU DE >0'//)                       #F
 110  FORMAT('%% ERREUR RADLIC : TYPE ',I6,' NON IMPLEMENTE ' )         #F
      END
