      SUBROUTINE MESELE(COOR,SIMP,I,QUAL,SURFA,IRET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MESURER LA QUALITE DU TRIANGLE I
C  ---  
C  IN :   COOR(2,*) ET SIMP(3,*) ET I LE NUMERO DU TRIANGLE
C  --  
C 
C  OUT :  QUAL : LA QUALITE 
C  ---    IRET : LE CODE : 0 SI OK , 2 SI NEGATIF , 4 NON EXISTANT
C
C  REMARQUE :  ON CALCULE : ALPHA * RAYON INSCRIT / DIAMETRE
C  --------    PAR ALPHA * SURFAC / ( DIAMETRE * DEMI PERIMETRE )
C              AVEC  QUAL = 1. SI TRIANGLE EQUILATERAL 
C  !!!!!!!! : SERA AFFICHEE 1. / QUAL ( POUR QUAL POSITIF STRICT )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C COOR : COORDONNEES DES COORS (E-S)
C SIMP : NUMEROS DES SOMMETS DES SIMPLEXES (E)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE 1989
C  ...................................................................
      DIMENSION COOR(2,*)
      INTEGER   SIMP(3,*)
      DIMENSION COTE(2,3),C(3),A(2,3)
      INTEGER   MB(3)
C
      DO 1 J=1,3
         MB(J) = SIMP(J,I)
    1 CONTINUE
      IF ( MB(1) .LE. 0 ) THEN 
         IRET = 4
         RETURN
      END IF
      DO 3 J=1,3
         DO 2 K=1,2
    2    A(K,J)=COOR(K,MB(J))
    3 CONTINUE
      COTE(1,1) =  A(1,2) - A(1,1)
      COTE(2,1) =  A(2,2) - A(2,1)
      COTE(1,2) =  A(1,3) - A(1,1)
      COTE(2,2) =  A(2,3) - A(2,1)
      COTE(1,3) =  A(1,3) - A(1,2)
      COTE(2,3) =  A(2,3) - A(2,2)
      SURFA = COTE(1,1) * COTE(2,2) - COTE(2,1) * COTE(1,2)
      IF ( SURFA .LE. 0. ) THEN
         IRET = 2 
      ELSE
         IRET = 0
      END IF
      SURFA = SURFA / 2.
      C(1) = COTE(1,1)**2 + COTE(2,1)**2
      C(2) = COTE(1,2)**2 + COTE(2,2)**2
      C(3) = COTE(1,3)**2 + COTE(2,3)**2
      DO 4 J=1,3
         C(J) = SQRT( C(J) )
    4 CONTINUE
      PERI   = ( C(1) + C(2) + C(3) ) / 2.
      COTMAX = MAX( C(1), C(2), C(3) )
      RINS   = SURFA / PERI
CCC      QUAL   = ( SQRT(3.)* COTMAX / RINS ) / 6.
      QUAL   =  ( 6. * RINS / COTMAX ) / SQRT(3.) 
      END
