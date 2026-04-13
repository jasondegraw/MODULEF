      SUBROUTINE CREPER ( PTM , EPS , AREP , BREP )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     CALCUL DU CHANGEMENT DE REPERE,LE NOUVEAU REPERE EST LIE AU
C ---       PLAN PTM ( SON ORIGINE EST O') TEL QUE :
C        O' SOIT DANS LE PLAN ET K' SOIT NORMAL  AU PLAN
C        ( O' PROJECTION DU PT (0,0,0) DANS PTM / K' DE COORD. PTM )
C        LA TRANSFORMATION EST DE LA FORME : M/R' = AREP * (M/R - BREP)
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C               YVES GROS        RNUR (DMPB) 24 FEVRIER  1986
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  PTM    : PLAN D'EQUATION  PTM(1)*X+PTM(2)*Y+PTM(3)*Z+PTM(4)=0.
C  EPS    : VALEUR D'EQUIVALENCE A 0.
C SORTIE
C  AREP   : MATRICE DE CHANGEMENT DE BASE DE R A R'
C  BREP   : VECTEUR DE CHANGEMENT D'ORIGINE DE O A O'
C ....................................................................
      DIMENSION PTM( 4 )
C  ON DOIT AVOIR  PTM(1)*2 + PTM(2)*2 + PTM(3)*2 = 1
C  ET LE MAX DES ABS(PTM(I)) CORRESPOND A  PTM(J) > 0
C
      DIMENSION AREP(3,3),BREP(3)
C 1- CALCUL DU VECTEUR TRANSLATION DE O A O '
      BREP( 1 ) = - PTM( 4 ) * PTM( 1 )
      BREP( 2 ) = - PTM( 4 ) * PTM( 2 )
      BREP( 3 ) = - PTM( 4 ) * PTM( 3 )
C 2- CALCUL DE LA MATRICE DE CHANGEMENT DE BASE DE R' A R
C     LA BASE (I' , J' , K') EST DEFINIE DANS (I , J , K) PAR:
C         I' & J' DANS LE PLAN PTM
C         K'      NORMAL AU PLAN
C         SI K' =  K  ALORS   I' = I   &   J' = J
C         SI K' =  I  ALORS   I' = J   &   J' = K
C         SI K' = -J  ALORS   I' = I   &   J' = K
C
      IF ( PTM(1) .GE. PTM(2) .AND. PTM(1) .GE. PTM(3) ) THEN
C
         ANORM = SQRT( PTM(1)*PTM(1) + PTM(2)*PTM(2) )
C
         AREP( 1 , 1 ) = -PTM(2)/ANORM
         AREP( 2 , 1 ) = -PTM(1)*PTM(3)/ANORM
         AREP( 3 , 1 ) =  PTM(1)
         AREP( 1 , 2 ) =  PTM(1)/ANORM
         AREP( 2 , 2 ) = -PTM(2)*PTM(3)/ANORM
         AREP( 3 , 2 ) =  PTM(2)
         AREP( 1 , 3 ) =  0.
         AREP( 2 , 3 ) =  ANORM
         AREP( 3 , 3 ) =  PTM(3)
C
      ELSE
C
         IF ( PTM(2) .GE. PTM(1) .AND. PTM(2) .GE. PTM(3) ) THEN
C
            ANORM = SQRT( PTM(1)*PTM(1) + PTM(2)*PTM(2) )
C
            AREP( 1 , 1 ) =  PTM(2)/ANORM
            AREP( 2 , 1 ) = -PTM(1)*PTM(3)/ANORM
            AREP( 3 , 1 ) = -PTM(1)
            AREP( 1 , 2 ) = -PTM(1)/ANORM
            AREP( 2 , 2 ) = -PTM(2)*PTM(3)/ANORM
            AREP( 3 , 2 ) = -PTM(2)
            AREP( 1 , 3 ) =  0.
            AREP( 2 , 3 ) =  ANORM
            AREP( 3 , 3 ) = -PTM(3)
C
         ELSE
C
C           PTM(3) .GT. PTM(1) .AND. PTM(3) .GT. PTM(2)
C
            ANORM = SQRT( PTM(1)*PTM(1) + PTM(3)*PTM(3) )
C
            AREP( 1 , 1 ) =  PTM(3)/ANORM
            AREP( 2 , 1 ) = -PTM(1)*PTM(2)/ANORM
            AREP( 3 , 1 ) =  PTM(1)
            AREP( 1 , 2 ) =  0.
            AREP( 2 , 2 ) =  ANORM
            AREP( 3 , 2 ) =  PTM(2)
            AREP( 1 , 3 ) = -PTM(1)/ANORM
            AREP( 2 , 3 ) = -PTM(2)*PTM(3)/ANORM
            AREP( 3 , 3 ) =  PTM(3)
C
         END IF
      END IF
      END
