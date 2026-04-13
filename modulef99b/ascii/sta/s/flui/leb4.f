      SUBROUTINE  LEB4 (M,NFICH)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C               ***************
C               * S. P.  LEB4 *
C               ***************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C ADRESSER , LIRE SUR LE FICHIER DE NO NFICH ET METTRE EN MC LE TAB.
C              'B4' EN ENTIER
C
C PARAMETRES D'ENTREE :
C ---------------------
C M: SUPER-TABLEAU
C NFICH: NO DU FICHIER (DOIT ETRE <0)
C
C REMARQUES :
C -----------
C AVANT EXECUTION LES TAB. 'B0' A 'B3' DOIVENT ETRE EN MC ET LE COMMUN
C /ALB/ INITIALISE
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      COMMON/ALB/N1(7),NB2,IAB2,LB2,NB3,IAB3,LB3,NB4,IAB4,LB4
      IF (NFICH.EQ.0)  RETURN
      LB4=M(IAB2+9)
      IAB4=0
      CALL READRE (2,CHAR4(NB4),IAB4,LB4,M,NSORTI)
      IACSD=0
      CALL SAUCSD (M,'B   ',M(N1(3)+29),N1,16,NCSD,IACSD)
      NBLOC=M(IAB2+5)
      NUNITE=IABS(NFICH)
      CALL OUVDIR (NUNITE,NBPAGE,LPAGE,IPLEC,0,M)
      IPAGE=IPLEC-NBLOC
      LGTAB=0
      IA=IAB4
      DO 1 I=1,NBLOC
      IA=IA+LGTAB
      LGTAB=M(IAB3+I)-M(IAB3+I-1)
      IPAGE=IPAGE+1
    1 CALL LEPDIR (NUNITE,IPAGE,M(IA),LGTAB)
      END
