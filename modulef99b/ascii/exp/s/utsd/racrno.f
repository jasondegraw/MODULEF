      SUBROUTINE RACRNO(LNONO,NONO,MP)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         SP RACRNO
C                       ------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTRUIRE LE TABLEAU MP CONTENANT LE NO DANS NONO DU PLUS
C  ----- NO PUIS DU SUIVANT ...
C        EXEMPLE : LNONO=3
C                  NONO : 15,7,12
C                  MP   :  2,3,1
C
C  PARAMETRES D ENTREE:
C  -------------------
C  LNONO : NBRE DE MOTS DU TABLEAU NONO
C  NONO  : TABLEAU DONT ON CHERCHE LA POSITION DU PLUS PETIT,...
C
C  PARAMETRE DE SORTIE :
C  --------------------
C  MP    : POSITION DANS NONO DU PLUS PETIT , ...
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN 189 ET IRIA PARIS OCTOBRE 1977
C ......................................................................
      DIMENSION NONO(*),MP(*)
C
            DO 1 I=1,LNONO
            IN=NONO(I)
            IP=1
                 DO 2 J=1,LNONO
                 IF(IN-NONO(J)) 2,2,3
    3            IP=IP+1
    2            CONTINUE
            MP(IP)=I
    1       CONTINUE
C
      END
