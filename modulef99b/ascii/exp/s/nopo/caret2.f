      SUBROUTINE CARET2(M,IANOP2,IANOP4,IANOP5,NARET,NA,NUME)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER LE TABLEAU DES ARETES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  NA       : MAJORATION DU NOMBRE D'ARETES
C
C  PARAMETRES DE SORTIE :
C  --------------------
C  NARET    : TABLEAU DES ARETES (IPNA,NS2)
C            IPNA : POINTEUR DE L'ARETE SUIVANTE AYANT LE MEME PLUS
C                   PETIT SOMMET
C            NS2 < 0 SI L'ARETE EST INTERNE
C                > 0 SI L'ARETE EST FRONTIERE
C  NA       : NOMBRE D'ARETES
C  NUME(NP) : TABLEAU DES POINTEURS SUR LES SOMMETS
C            NUME(I) = NUMERO DE LA 1ERE ARETE AYANT I POUR PLUS
C                      PETIT SOMMET
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PISTRE      I.N.R.I.A.     05/01/83
C  ...................................................................
      DIMENSION M(*),NONO(20),NOPOI(8),NREF(26),COOR(3,8),
     +          NARET(2,*),NUME(*),IFARET(2,12,5)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IMPLEC,
     +              INILEC,IFILL
      COMMON/UNITES/LEC,IMP,IFUNI(30)
 1000 FORMAT(' %% ERREUR CARET2 : TAILLE DU TABLEAU DES ARETES TROP',
     +       ' PETITE')
      DATA IFARET/ 1, 2,  2, 3,  3, 1, 18*0,
     +             1, 2,  2, 3,  3, 4,  4, 1, 16*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 4,  3, 4, 12*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 5,  3, 6,  4, 5,
     +             5, 6,  6, 4, 6*0,
     +             1, 2,  2, 3,  3, 4,  4, 1,  1, 5,  2, 6,  3, 7,
     +             4, 8,  5, 6,  6, 7,  7, 8,  8, 5/
      NE     = M(IANOP2 + 4)
      NP     = M(IANOP2 + 21)
C
C    INITIALISATIONS
C    ---------------
      NAS = 0
      DO 2 I=1,NP
         NUME(I) = 0
    2 CONTINUE
C
C    REMPLISSAGE DU TABLEAU DES ARETES
C    ---------------------------------
      INOP5 = IANOP5
      DO 20 IE=1,NE
      CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5,NCGE,NDSDE,NNO,NONO,
     +            NPO,NOPOI,COOR,NREF)
      NBAE = NBARET(NCGE)
      DO 18 I=1,NBAE
C
C    LISTE DES ARETES
C    ----------------
      IP1 = IFARET(1,I,NCGE-2)
      IP2 = IFARET(2,I,NCGE-2)
      NP1  = MIN(NOPOI(IP1),NOPOI(IP2))
      NP2  = MAX(NOPOI(IP1),NOPOI(IP2))
      IANA = NUME(NP1)
      IF (IANA .NE. 0) GO TO 12
      NUME(NP1) = NAS + 1
      GO TO 16
   12 CONTINUE
      IF (NP2 .NE. ABS(NARET(2,IANA))) GO TO 13
      NARET(2,IANA) = - NARET(2,IANA)
      GO TO 18
   13 CONTINUE
      IANA1 = NARET(1,IANA)
      IF (IANA1 .EQ. 0) GO TO 14
      IANA = IANA1
      GO TO 12
   14 CONTINUE
      NARET(1,IANA) = NAS + 1
   16 CONTINUE
      NAS          = NAS + 1
      IF (NAS .GT. NA) THEN
         WRITE(IMP,1000) NA
         STOP
      END IF
      NARET(1,NAS) = 0
      NARET(2,NAS) = NP2
   18 CONTINUE
   20 CONTINUE
      NA = NAS
      END
