      SUBROUTINE MESELP(COOR,SIMP,I,QUAL,VOLUME,IRET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MESURER LA QUALITE DU PENTAEDRE I
C  ---   CALCULER AU PASSAGE LE VOLUME
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C COOR : COORDONNEES DES POINTS
C SIMP : NUMEROS DES SOMMETS DES ELEMENTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE 1989
C  ...................................................................
      DIMENSION COOR(3,*)
      INTEGER SIMP(6,*)
      DIMENSION COTE(3,9),C(9),A(3,6)
      INTEGER MB(6),NUA1(9),NUA2(9),S3(3)
      INTEGER NFACE(4,5) 
      DIMENSION C24(3),C53(3)
      DIMENSION X(3),Y(3),Z(3),W1(3),W2(3)
C     ---  LES SOMMETS LOCAUX DES 9 ARETES :
      DATA NUA1/ 1, 2, 3, 1, 2, 3, 4, 5, 6/
      DATA NUA2/ 2, 3, 1, 4, 5, 6, 5, 6, 4/
C     ---   LES SOMMETS LOCAUX DES 5 FACES :
      DATA NFACE /1,3,2,0,  1,4,6,3,  1,2,5,4,  4,5,6,0,  2,3,5,6 /
C     --------------------------------------------------------
C     ------   COEFFICIENT DE NORMALISATION :  ALPHA    ------
C     ---   ===> QUALITE D'UN TETRAEDRE EQUILATERAL = 1.   ---  
C                ????
C     --------------------------------------------------------
      ALPHA = SQRT(2.) / ( 4. * SQRT(3.) ) 
C     
      IRET = 0
      DO 1 J=1,6
         MB(J) = SIMP(J,I)
    1 CONTINUE
      IF ( MB(1) .LE. 0 ) THEN
         QUAL = 0.
         RETURN
      END IF
      DO 3 J=1,6
         DO 2 K=1,3
    2    A(K,J) = COOR(K,MB(J))
    3 CONTINUE 
      DO 5 J=1,9
         J1 = NUA1(J)
         J2 = NUA2(J)
         DO 4 K=1,3 
            COTE(K,J) = A(K,J2) - A(K,J1)
    4    CONTINUE
    5 CONTINUE
C     ------------------------------------------------------------- 
C     CALCUL DU VOLUME : 
C     LE VOLUME EST LA SOMME DES VOLUMES DES TETRAEDRES 1234, 2354 
C                                                    ET 5364 
C     -------------------------------------------------------------
      VOLUM1 =  
     +       COTE(1,1) * ( COTE(2,3)*COTE(3,4) - COTE(3,3)*COTE(2,4) ) 
     +    +  COTE(2,1) * ( COTE(3,3)*COTE(1,4) - COTE(1,3)*COTE(3,4) ) 
     +    +  COTE(3,1) * ( COTE(1,3)*COTE(2,4) - COTE(2,3)*COTE(1,4) ) 
      VOLUM1 = - VOLUM1
      C24(1) = A(1,4) - A(1,2)
      C24(2) = A(2,4) - A(2,2)
      C24(3) = A(3,4) - A(3,2)
      VOLUM2 =  
     +       COTE(1,2) * ( COTE(2,5)*C24(3)    - COTE(3,5)*C24(2)    ) 
     +    +  COTE(2,2) * ( COTE(3,5)*C24(1)    - COTE(1,5)*C24(3)    ) 
     +    +  COTE(3,2) * ( COTE(1,5)*C24(2)    - COTE(2,5)*C24(1)    ) 
      VOLUM2 = - VOLUM2
      C53(1) = A(1,3) - A(1,5)
      C53(2) = A(2,3) - A(2,5)
      C53(3) = A(3,3) - A(3,5)
      VOLUM3 =  
     +       C53(1)    * ( COTE(2,8)*COTE(3,7) - COTE(3,8)*COTE(2,7) ) 
     +    +  C53(2)    * ( COTE(3,8)*COTE(1,7) - COTE(1,8)*COTE(3,7) ) 
     +    +  C53(3)    * ( COTE(1,8)*COTE(2,7) - COTE(2,8)*COTE(1,7) ) 
      VOLUME = VOLUM1 + VOLUM2 + VOLUM3
      VOLUME = VOLUME / 6.
      IF ( VOLUME .LE. 0. ) THEN 
         IRET =  1  
         QUAL = -1.
         RETURN
      END IF
      END
