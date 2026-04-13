      SUBROUTINE ISMAIL(LCOPNP,NCACAR,MAIL,IA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  TROUVER L'ADRESSE DE L'ELEMENT SUIVANT DANS MAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN  :
C  --
C     LCOPNP : .TRUE. SI NOEUDS ET POINTS COINCIDENT PARTOUT
C     NCACAR : 0 SI TOUS LES POINTS N'ONT D'AUTRE CARACTERISTIQUE QUE
C                LEURS COORDONNEES
C     MAIL   : SANS COMMENTAIRE !
C     IA     : POINTEUR DANS MAIL DU 1.ER ENREGISTREMENT DE L'ELEMENT
C  OUT :
C  ---
C     IA  MIS A JOUR
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : A GOLGOLAB   INRIA AOUT-1987
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER MAIL(*)
      LOGICAL LCOPNP
C
      IA = IA + 2
      NMAE = MAIL(IA)
      IA = IA + 2
      NTALIR = MAIL(IA)
      IF ( NCACAR .NE. 0 )  IA = IA + 1
      IA = IA + 1
      NNO = MAIL(IA)
      IA = IA + NNO
      IF ( LCOPNP ) GOTO 2
      IA = IA+1
      NPO = MAIL(IA)
      IA = IA + NPO
    2 CONTINUE
      IF ( NTALIR .EQ. 0 ) THEN
         IA = IA + 1
         RETURN
      ENDIF
      IA = IA + NMAE + 1
      END
