C/MEMBR ADD NAME=caret3.f,SSI=0
      SUBROUTINE CARET3(NCGE,NPOS,NOPOI,NARET,NA,NUME)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. CARET3
C                     -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CREER LE TABLEAU DES ARETES DE L' ELEMENT ACTUEL
C ---
C PARAMETRES D ENTREE :
C -------------------
C NPOS     : POSITION DU POINT OU L ON AFFINE
C NOPOI    : NUMERO DES POINTS DE L' ELEMENT
C NCGE     : CODE DE LA GEOMETRIE
C
C PARAMETRES DE SORTIE :
C ----------------------
C NARET    : TABLEAU DES ARETES (IPA,NS2,IREF)
C            IPA : NUMERO DE L'ARETE SUIVANTE
C            NS2 < 0 SI L'ARETE EST INTERNE
C                > 0 SI L'ARETE EST FRONTIERE
C NA       : NOMBRE D'ARETES
C NUME(NP) : TABLEAU DES POINTEURS SUR LES SOMMETS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PISTRE . GEORGE       I.N.R.I.A.     JUIN 83
C               MODIF  L. FRANCEZ     SIMULOG        AVRIL 1995
C ....................................................................
C
C IN :
      INTEGER  NARET(2,*),NUME(*),NOPOI(*),NPOS(*),
     +         NCGE, NA
C
C
C WORK :
C
      INTEGER ICHOIX(4), NAS, NBAE, NBPO, I, J, IA1, IA2, IP1, IP2,
     +        NP1, NP2, IANA, IANA1
C
      INTEGER  SOMARE, NBAREG, NBSOME
      EXTERNAL SOMARE, NBAREG, NBSOME
C
C    INITIALISATIONS
C    ---------------
      NAS  = NA
      NBAE = NBAREG(NCGE)
      NBPO = NBSOME(NCGE)
C
C    NE CHOISIR QUE CERTAINES ARETES
C    -------------------------------
      DO 3 J=1,NBAE
         ICHOIX(J) = 0
    3 CONTINUE
      DO 4 J=1,NBPO
         IF ( NPOS(J) .EQ. 0 ) GO TO 4
         IA1 = J
         IA2 = MOD(J+NBAE-2,NBAE) + 1
         ICHOIX(IA1) = 1
         ICHOIX(IA2) = 1
    4 CONTINUE
C
C    REMPLISSAGE DU TABLEAU DES ARETES
C    ---------------------------------
      DO 18 I=1,NBAE
         IF ( ICHOIX(I) .EQ. 0 ) GO TO 18
C
C    LISTE DES ARETES
C    ----------------
         IP1 = SOMARE(1,I,NCGE)
         IP2 = SOMARE(2,I,NCGE)
         NP1  = MIN0(NOPOI(IP1),NOPOI(IP2))
         NP2  = MAX0(NOPOI(IP1),NOPOI(IP2))
         IANA = NUME(NP1)
         IF (IANA .NE. 0) GO TO 12
         NUME(NP1) = NAS + 1
         GO TO 16
   12    CONTINUE
         IF (NP2 .NE. IABS(NARET(2,IANA))) GO TO 13
         NARET(2,IANA) = - ABS(NARET(2,IANA))
         GO TO 18
   13    CONTINUE
         IANA1 = NARET(1,IANA)
         IF (IANA1 .EQ. 0) GO TO 14
         IANA = IANA1
         GO TO 12
   14    CONTINUE
         NARET(1,IANA) = NAS + 1
   16    CONTINUE
         NAS          = NAS + 1
         NARET(1,NAS) = 0
         NARET(2,NAS) = NP2
   18 CONTINUE
      NA = NAS
      END
