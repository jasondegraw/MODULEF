      SUBROUTINE LECVCU (NNCV,NBNZA,RTVCU,NBGROU,NBNOD,TVCUL,TVCU)
C
C***********************************************************************
C     BUT : PROBLEME DE CONTACT/FROTTEMENT :
C           DETERMINATION DU VECTEUR TVCU DES LIMITES DES DEPLACEMENTS
C           NORMAUX VCU PAR NOEUDS DE CONTACT.
C           POUR TOUTE ZONE DE CONTACT, IL EST POSSIBLE D'ADMETTRE NON
C           PAS UNE LIMITE VCU NORMAL UNIFORME, MAIS UNE SERIE DE
C           VALEURS 'EN ESCALIER'. ON INDIQUE CELA EN FOURNISSANT UNE
C           VALEUR VCU .GE. 1.E+15 ET DES DETAILS COMPLEMENTAIRES SONT
C           ALORS DEMANDES POUR CHACUNE DES ZONES AINSI SIGNALEES :
C            - NOMBRE NBGR DE VALEURS DE VCU SUR LA ZONE,
C            - POUR CHACUNE DE CES VALEURS :
C              - NOMBRE DE NOEUDS DE CONTACT CONCERNES,
C              - VALEUR REELLEMENT ADMISE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, MARS 1990                    :
C-----------------------------------------------------------------------
C
      INTEGER          DEB,FIN,NBGROU(*),NBNOD(NBZC,*),
     .                 NBNZA(2,NBZC),NNCV(2,NBNC),ZONE
      REAL             RTVCU(NBZC),TVCUL(NBZC,*)
      DOUBLE PRECISION DVCU,TVCU(NBNC)
      COMMON /CTFPAR/  CTFPA1(5),NBZC,CTFPA2,NBNC,CTFPA3(7)
C
      FIN   = 0
      DO 3 ZONE=1,NBZC
      NBNDZ = NBNZA(1,ZONE)
      DEB   = FIN + 1
      FIN   = FIN + NBNDZ
      DVCU  = DBLE (RTVCU(ZONE))
      IF (DVCU .LT. .99D15)  THEN
         DO 1 I=DEB,FIN
    1    TVCU(I) = DVCU
      ELSE
         NBGR = NBGROU(ZONE)
         IFIN = DEB - 1
         DO 2 I=1,NBGR
         IDEB = IFIN + 1
         IFIN = IFIN + NBNOD(ZONE,I)
         DVCU = DBLE (TVCUL(ZONE,I))
         DO 2 J=IDEB,IFIN
    2    TVCU(J) = DVCU
      END IF
    3 CONTINUE
C
      END
