      SUBROUTINE LECTAS (IN,NMAI1,IVEC,M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C           ****************
C           * S. P. LECTAS *
C           ****************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C LIRE DS LES TAB. /TAI ASS. A LA SD MAIL LA LISTE DES NOS DES NOEUDS
C VOISINS DU NOEUD NO IN , METTRE CETTE LISTE DANS LE TAB. IVEC
C
C PARAMETRES D'ENTREE :
C ---------------------
C IN: NO DU NOEUD DONT ON LISTE LES VOISINS
C NMAI1: TAB. 'MAI1'
C M: SUPER-TABLEAU
C
C PARAMETRES DE SORTIE :
C ----------------------
C IVEC: TAB. CONTENANT LA LISTE DES VOISINS : IVEC(1)=1 SI LE NOEUD IN
C EST SUR LA FRONTIERE,0 SINON ; IVEC(2)=NB DE VOISINS ; IVEC(J),J>2=
C LISTE DES VOISINS
C
C REMARQUE :
C ----------
C LE COMMUN /TABCOM/ DOIT ETRE INITIALISE AVANT EXECUTION
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NMAI1(*),IVEC(*)
      COMMON/TABCOM/NBTAB,NBCOL,NENT,NTAM
C
C     INITIALISATIONS
C
      I1=NTAM-NBTAB
      I2=NTAM-1
      IVEC(1)=0
      IDC=2
      DO 1 I=I1,I2
C
C     TROUVER LE TAB. /TAI
C
      J1=22*(I-1)+1
      CALL TROUVE (NTT,CHAR4(NMAI1(J1)),IA,L,NUMC,M)
C
C     LIRE LE IN-EME ELEMENT DE CE TAB.
C
      J=IA-1+IN
      NN=M(J)
      IF (NN) 2,4,3
    2 NN=-NN
      IVEC(1)=1
C
C     DECODER LE NOMBRE NN , LE METTRE DANS IVEC
C
    3 IDC=IDC+NBCOL
      NP=NENT**NBCOL
      NR=0
      KK=IDC
      DO 5 J=1,NBCOL
      K=IDC+1-J
      NP=NP/NENT
      IVEC(K)=(NN-NR)/NP
      IF (IVEC(K).EQ.0) KK=KK-1
    5 NR=NR+IVEC(K)*NP
    1 CONTINUE
    4 IVEC(2)=KK-2
      END
