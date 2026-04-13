      SUBROUTINE SCRICO(A,NR,NC,IOPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CHANGER LIGNES-COLONNES DE LA MATRICE DE RAIDEUR ET DES
C  ---   SECONDS MEMBRES POUR L'ELEMENT DE COQUE TRIACQH1
C  PARAMETRES D'ENTREE
C  -------------------
C   A    : MATRICE DE DIMENSION NR X NC CONTENANTE:
C          EN ENTREE: LA MATRICE DE RAIDEUR OU LES SECONDS
C          MEMBRES AVANT LE CHANGEMENT LIGNES-COLONNES
C          EN SORTIE: CES MATRICES APRES LE CHANGEMENT
C   NR   : NOMBRE DE LIGNES DE LA MATRICE A
C   NC   : NOMBRE DE COLONNES DE LA MATRICE A
C   IOPT : 0 CALCUL DES SECONDES MEMBRES(CHANGEMENT DES COLONNES)
C          1 CALCUL DE LA MATRICE DE RAIDEUR
C            (CHANGEMENT LIGNES-COLONNES)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEURS : CLAUDIA CHINOSI - DONATELLA MARINI
C                  I.A.N.-C.N.R.  PAVIA- NOVEMBRE 1980
C ....................................................................
      DOUBLE PRECISION A,DEP
      DIMENSION A(NR,*)
      IF(IOPT.EQ.0) GO TO 10
C
C   CHANGEMENT LIGNES-COLONNES
C
      DO 1 L=2,8,3
      IC=L+6
      IC1=IC+1
      DO 2 I=1,9
      IR=I+6
      DEP=A(IR,IC)
      A(IR,IC)=-A(IR,IC1)
      A(IR,IC1)=DEP
    2 CONTINUE
      DO 3 J=1,9
      JC=J+6
      DEP=A(IC,JC)
      A(IC,JC)=-A(IC1,JC)
      A(IC1,JC)=DEP
    3 CONTINUE
    1 CONTINUE
C
C   CHANGEMENT DES LIGNES DE LA MATRICE A
C
      II=3
      IR=4
      I0=6
      I1=16
      DO 6 NBLOC=1,2
      IFI=II+2
      DO 4 I=II,IFI
      I4=I+IR
      DO 4 J=1,NC
      DEP=A(I,J)
      A(I,J)=A(I4,J)
      A(I4,J)=DEP
    4 CONTINUE
      DO 5 J=1,NC
      DEP=A(I0,J)
      A(I0,J)=A(I1,J)
      A(I1,J)=DEP
    5 CONTINUE
      II=II+6
      I0=I0+6
      I1=I1+1
      IR=1
    6 CONTINUE
      DO 11 J=1,NC
      DEP=A(17,J)
      A(17,J)=A(13,J)
      A(13,J)=DEP
   11 CONTINUE
      DO 13 I=16,17
      I2=I-2
      DO 12 J=1,NC
      DEP=A(I,J)
      A(I,J)=A(I2,J)
      A(I2,J)=DEP
   12 CONTINUE
   13 CONTINUE
C
C   CHANGEMENT DES COLONNES DE LA MATRICE A
C
   10 CONTINUE
      J0=6
      J1=16
      JC=4
      JJ=3
      DO 7 NBLOC=1,2
      JF=JJ+2
      DO 8 J=JJ,JF
      J4=J+JC
      DO 8 I=1,NR
      DEP=A(I,J)
      A(I,J)=A(I,J4)
      A(I,J4)=DEP
    8 CONTINUE
      DO 9 I=1,NR
      DEP=A(I,J0)
      A(I,J0)=A(I,J1)
      A(I,J1)=DEP
    9 CONTINUE
      JJ=JJ+6
      J0=J0+6
      J1=J1+1
      JC=1
    7 CONTINUE
      DO 14 I=1,NR
      DEP=A(I,17)
      A(I,17)=A(I,13)
      A(I,13)=DEP
   14 CONTINUE
      DO 16 J=16,17
      J2=J-2
      DO 15 I=1,NR
      DEP=A(I,J)
      A(I,J)=A(I,J2)
      A(I,J2)=DEP
   15 CONTINUE
   16 CONTINUE
      END
