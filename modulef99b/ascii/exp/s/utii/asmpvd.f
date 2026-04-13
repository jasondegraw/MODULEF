      SUBROUTINE ASMPVD(A,B,C,I1,NDSM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       SP:ASMPVD
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:
C -----
C MULTIPLICATION DE LA MATRICE A,SYMETRIQUE,(DONT LA PARTIE SUPERIEURE
C EST STOCKEE,DE HAUT EN BAS,DE GAUCHE A DROITE),PAR NDSM VECTEURS
C (BE(NDSM,1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE:
C ---------------------
C A: MATRICE A
C B: TABLEAU DE NDSM VECTEURS
C I1 : DIMENSION DES VECTEURS
C NDSM:NOMBRE DE VECTEURS
C
C PARAMETRE DE SORTIE:
C ---------------------
C C:LES NDSM VECTEURS RESULTATS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M,LAN189,PARIS,MARS 1980
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION A,B,C
      DIMENSION A(*),B(NDSM,I1),C(NDSM,I1)
      DO1 K=1,NDSM
               DO2 I=1,I1
               C(K,I)=0.D0
                        DO3 J=1,I1
                        IF(J.LT.I) GOTO4
                        II=(J-1)*J/2+I
                        GOTO 5
    4                   II=(I-1)*I/2+J
    5                   C(K,I)=C(K,I)+A(II)*B(K,J)
    3                   CONTINUE
    2          CONTINUE
    1 CONTINUE
      END
