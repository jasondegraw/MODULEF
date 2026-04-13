      SUBROUTINE SCRICB(A,NR,NC,IOPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CHANGER LIGNES-COLONNES DE LA MATRICE DE RAIDEUR ET DES
C  ---   SECONDS MEMBRES POUR L'ELEMENT DE COQUE TRIACPH1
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
C   ADAPTE PAR P. SAMIER A PARTIR DE SCRICO (CF. TRIA CQH1)
C ....................................................................
      DOUBLE PRECISION A,DEP1,DEP2
      DIMENSION A(NR,*)
      IF(IOPT.EQ.0) GO TO 10
C
C   CHANGEMENT DES LIGNES DE LA MATRICE A
C
      II=7
      IR = 12
      IFI=II+2
      DO 4 I=II,IFI
      I4=I+IR
      I5=I+3
      I6=I+6
      DO 4 J=1,NC
      DEP1=A(I,J)
      A(I,J)=A(I4,J)
      DEP2=A(I5,J)
      A(I5,J)=DEP1
      DEP1=A(I6,J)
      A(I6,J)=DEP2
      A(I4,J)=DEP1
    4 CONTINUE
      II=II+9
      IR=6
      IFI = II + 2
      DO 5 I=II,IFI
      I4 = I+IR
      DO 5 J=1,NC
      DEP1 = A(I,J)
      A(I,J) = A(I4,J)
      A(I4,J) = DEP1
    5 CONTINUE
C
C   CHANGEMENT DES COLONNES DE LA MATRICE A
C
   10 CONTINUE
      JC=12
      JJ=7
      JF=JJ+2
      DO 8 J=JJ,JF
      J4=J+JC
      J5 = J + 3
      J6 = J + 6
      DO 8 I=1,NR
      DEP1=A(I,J)
      A(I,J)=A(I,J4)
      DEP2=A(I,J5)
      A(I,J5)=DEP1
      DEP1=A(I,J6)
      A(I,J6)=DEP2
      A(I,J4)=DEP1
    8 CONTINUE
      JJ=JJ+9
      JC=6
      JFJ = JJ + 2
      DO 9 J=JJ,JFJ
      J4 = J+JC
      DO 9 I=1,NR
      DEP1 = A(I,J)
      A(I,J) = A(I,J4)
      A(I,J4) = DEP1
    9 CONTINUE
      END
