      SUBROUTINE RADLID(M,XM,DM,NFBDCL,NCLRL,NDSM,B,NZBDCL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     UTILITAIRE RADLID
C                     -----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT:
C   ----
C       RETOURNER DANS LA BASE DES DEGRES DE LIBERTE INITIAUX
C       C-A-D AVANT PRISE EN COMPTE DES C.L EN RELATION LINEAIRE
C
C   PARAMETRES D ENTREE:
C   --------------------
C       M,XM,DM, SUPER-TABLEAU DE TRAVAIL
C       NFBDCL   NO DU SUPPORT DE LA S.D BDCL
C       NCLRL    NBRE DE C.L EN RELATION LINEAIRE
C       NDSM     NBRE DE SECONDS MEMBRES
C
C   PARAMETRE D ENTREE ET DE SORTIE:
C   -------------------------------
C       B TABLEAU(NDSM,NBRE TOTAL DE D.L) SECONDS MEMBRES
C         TRAITE ICI COMME UN VECTEUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA  OCTOBRE 1977
C               MARINA VIDRASCU   MARS 1986
C MODIFICATION : AOUT 90  ++
C ......................................................................
      DOUBLE PRECISION S,SA,SB,DM,B
      DIMENSION B(*),M(*),XM(*),DM(*),NZBDCL(3,0:6)
C
      IMPRIM = IINFO('I')
C
      IABCL2 = NZBDCL(2,2)
      NTYB   = M(IABCL2)
      CALL TYPMOT(NTYB,NBREMO)
      NCART  = M(IABCL2+1)
      NCLRL  = M(IABCL2+2)
      NOPFI  = M(IABCL2+3)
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
     +                      L6,(DM((M(IABDC6)-1)/NBREMO+J),J=1,L6)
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
C         NNNN = NTRL+1     OPTIM
C         NNN2 = NTRL*2+1    OPTIM
         SB   = 0.D0
C
C        S VALEUR DU J-EME COEFFICIENT DE LA RELATION LINEAIRE
C        SB VALEUR DU PLUS GRAND COEFFICIENT  '         '
C        KMAX SON INDICE DANS LA R.L
C
C        BOUCLE SUR LES TERMES DE LA C.L
C
         DO 3 J=1,NTRL
            IF (NBREMO.EQ.1) THEN
               S = ABS(XM(IA6+J))
            ELSE
               S = DABS(DM((IA6-1)/NBREMO  +J+1))
            ENDIF
            IF (S.GT.SB) THEN
               SB   = S
               KMAX = J
            ENDIF
 3       CONTINUE
C
C        NOMAX NO DU D.L DE COEFFICIENT MAX EN VALEUR ABSOLUE DE LA R.L
C
         IF (NBREMO.EQ.1)THEN
            SB = XM(IA6+KMAX)
         ELSE
            SB = DM((IA6-1)/NBREMO+KMAX+1)
         ENDIF
         NOMAX = NDL(M(IA5-1+2*KMAX))+M(IA5+2*KMAX)
         IBB   = (NOMAX-1)*NDSM
C
C        BOUCLE SUR LES SECONDS MEMBRES
C
         DO 5 IBN=1,NDSM
            SA = 0.D0
C
C           BOUCLE SUR LES TERMES DE LA R.L
C
            DO 4 IA=1,NTRL
               IF (IA.NE.KMAX) THEN
                  IF  (NBREMO.EQ.1) THEN
                     S = XM(IA6+IA)
                  ELSE
                     S = DM((IA6-1)/NBREMO + IA+1)
                  ENDIF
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
C
C100  FORMAT(' ERROR: IN DERECH STORAGE OPTIONOF D.S. BDCL='            #GB
C    +,I15,' NO FILE=',I15,' INSTEAD OF >0'//)                          #GB
C
 100  FORMAT(' ERREUR:DANS DERECH OPTION DE STOCKAGE DE LA S.D BDCL='   #F
     +,I15,' NO FICHIER=',I15,' AU LIEU DE >0'//)                       #F
C
      END
