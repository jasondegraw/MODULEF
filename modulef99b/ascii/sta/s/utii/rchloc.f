      SUBROUTINE RCHLOC(A,B,NC1,LA,NDSM)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C              SP:RCHLOC
C              --------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C -----
C PERMET LA REMONTEE SUR DES DEGRES DE LIBERTE INTERNES
C APRES UNE DECOMPOSITION LOCALE PAR CHOLESKY (CF-CHOLOC)
C C EST A DIRE RESOUD LE SYSTEME LX=B,OU L EST UNE MATRICE
C TRIANGULAIRE INFERIEURE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE:
C --------------------
C A: MATRICE TRIANGULAIRE INFERIEURE,STOCKEE ,DE HAUT EN BAS,
C DE DROITE A GAUCHE
C B : TABLEAU DES SECONDS MEMBRES
C NC1: DIMENSION DES VECTEURS B
C LA : DIMENSION DU TABLEAU A
C NDSM : NOMBRE DE SECONDS MEMBRES
C         --------------------
C PARAMETRES RESULTATS :
C ----------------------
C B : LES NDSM SOLUTIONS DU SYSTEME
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: DUPUY J M,LAB:LAN189,PARIS JANVIER 1981
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ..................................................................
      DOUBLE PRECISION A,B,S
      DIMENSION A(*),B(NDSM,*)
      DO3 J=1,NDSM
      B(J,NC1)=B(J,NC1)/A(LA)
      N1=NC1-1
      DO1 I=1,N1
      S=0.D0
      II=N1-I+1
      I1=II+1
                DO2 K=I1,NC1
                N2=(K-1)*K/2
                S=S+A(N2+II)*B(J,K)
    2           CONTINUE
      N2=(II+1)*II/2
      B(J,II)=(B(J,II)-S)/A(N2)
    1 CONTINUE
    3 CONTINUE
      END
