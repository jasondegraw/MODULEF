      SUBROUTINE SOFACE(NSIMP,IEL,IFA,NUMERO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TROUVER LES SOMMETS NUMERO DE LA FACE IFA DE L'ELEMENT IEL
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL G INRIA 1988
C  ...................................................................
      INTEGER NSIMP(3,*),NUMERO(2)
      INTEGER NFACE(2,3)
C     ---   LES SOMMETS LOCAUX DES 4 FACES :
      DATA NFACE /2,3, 3,1, 1,2/
C     ---   LES SOMMETS GLOBAUX DE LA FACE IFA :
      NUMERO(1) = NSIMP(NFACE(2,IFA),IEL)
      NUMERO(2) = NSIMP(NFACE(1,IFA),IEL)
      END
