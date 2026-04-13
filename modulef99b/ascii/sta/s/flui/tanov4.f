      SUBROUTINE TANOV4 (M,ITAB,NMAI0,NMAI1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C             ****************
C             * S. P. TANOV4 *
C             ****************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C CONCATENER ITAB ; REMPLIR LES TAB. ASS. A LA SDS MAIL DE NOMS /TA1,
C /TA2,...LES TAB. /TABI DE DIMENSION NOE CONTIENNENT LA LISTE DES VOI-
C SINS
C
C PARAMETRES D'ENTREE :
C ---------------------
C M: SUPER-TABLEAU
C ITAB: TABLEAU DE LA LISTE DES VOISINS
C NMAI0: TABLEAU 'MAI0'
C NMAI1: TABLEAU 'MAI1'
C
C REMARQUE :
C ----------
C AVANT EXECUTION LE COMMUN /TABCOM/ DOIT ETRE INITIALISE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NMAI0(*),NMAI1(*),ITAB(*)
      COMMON/TABCOM/NBTAB,NBCOL,NENT,NTAM
C
C     INITIALISATIONS
C
      NTAM=NMAI0(32)
      N=NTAM-NBTAB
      IDC=1-NBCOL
      NTAM=NTAM-1
      DO 1 I=N,NTAM
      IDC=IDC+NBCOL
      I1=22*(I-1)+1
C
C     TROUVER L'ADRESSE DE/TAI
C
      CALL TROUVE (NTT,CHAR4(NMAI1(I1)),IA,L,NUMC,M)
      IA=IA-1
      K1=IDC+1
      K2=IDC+NBCOL
      DO 1 J=1,L
      IFR=0
C
C     LE NOEUD J EST-IL SUR LA FRONTIERE ?
C
      IF (IDC.EQ.1) IFR=ITAB(J)
      NP=1
      NN=0
C
C     CONCATENER LA J-EME LIGNE
C
      DO 2 K=K1,K2
      IF (ITAB(J+(K-1)*L).EQ.0) GOTO 3
      NN=NN+NP*ITAB (J+(K-1)*L)
      IF (K.EQ.K2)  GOTO 3
      NP=NP*NENT
    2 CONTINUE
    3 IF (IFR.GT.0) NN=-NN
    1 M(IA+J)=NN
      END
