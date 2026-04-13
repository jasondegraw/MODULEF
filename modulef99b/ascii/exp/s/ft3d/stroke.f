      SUBROUTINE STROKE(MAXI,NBRES,X,Y)
      INTEGER NBRES,MAXI
      REAL X(MAXI),Y(MAXI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT : ENTREE D'UNE COURBE POINTS PAR POINTS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     ELLE PERMET DE RENTRER DES POINTS A PARTIR DE L'ECRAN
C     MAXI;TAILLE DES BUFFER X,Y
C     NBRES;NOMBRE DE COORDONNEES EFFECTIVEMENT RENDUES
C     X,Y COORDONNEES DES POINTS ENTRES DANS L'ESPACE DE L'APPEL DE STRO
      include 'data_f3d.ins'
      INTEGER IT1(2)
      INTEGER IBID(1),I
      REAL A,B,C,D
C
      IBID(1)=NBRES
      IT1(1)=MAXI
C     PAS DE CONTRAINTES
      IT1(2)=0
      CALL ITRCTG(4,X,Y,X,IT1,IBID,IBID,' ')
      NBRES=IBID(1)
      A=(ONTOI(1)-ONTOI(2))/(WITHNI(1)-WITHNI(2))
      B=ONTOI(1)-WITHNI(1)*A
      C=(ONTOI(3)-ONTOI(4))/(WITHNI(3)-WITHNI(4))
      D=ONTOI(3)-WITHNI(3)*C
      DO 1 I=1,NBRES
        X(I)=(X(I)-B)/A
        Y(I)=(Y(I)-D)/C
1     CONTINUE
      END
