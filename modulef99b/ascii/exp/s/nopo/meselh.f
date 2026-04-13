      SUBROUTINE MESELH(COOR,SIMP,I,QUAL,VOLUME,IRET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MESURER LA QUALITE DE L'HEXAEDRE I
C  ---   CALCULER AU PASSAGE LE VOLUME
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C COOR : COORDONNEES DES POINTS
C SIMP : NUMEROS DES SOMMETS DES ELEMENTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE 1989
C  ...................................................................
      DIMENSION COOR(3,*)
      INTEGER SIMP(8,*)
      DIMENSION COTE(3,12),C(12),A(3,8) 
      DIMENSION C16(3),C31(3),C81(3),C83(3),C63(3)
      INTEGER MB(8),NUA1(12),NUA2(12),S3(3)
      INTEGER NFACE(4,6) 
      DIMENSION X(3),Y(3),Z(3),W1(3),W2(3)
C     ---  LES SOMMETS LOCAUX DES 12 ARETES :
      DATA NUA1/ 1, 2, 3, 4, 1, 2, 3, 4, 5, 6, 7, 8/
      DATA NUA2/ 2, 3, 4, 1, 5, 6, 7, 8, 6, 7, 8, 5/
C     ---   LES SOMMETS LOCAUX DES 6 FACES :
      DATA NFACE /1,4,3,2,  1,5,8,4,  1,2,6,5,  5,6,7,8,  2,3,7,6,
     +            3,4,8,7/
C     --------------------------------------------------------
C     ------   COEFFICIENT DE NORMALISATION :  ALPHA    ------
C     ---   ===> QUALITE D'UN TETRAEDRE EQUILATERAL = 1.   --- 
C                ???
C     --------------------------------------------------------
      ALPHA = SQRT(2.) / ( 4. * SQRT(3.) ) 
C     
      IRET = 0
      DO 1 J=1,8
         MB(J) = SIMP(J,I)
    1 CONTINUE
      IF ( MB(1) .LE. 0 ) THEN
         QUAL = 0.
         RETURN
      END IF
      DO 3 J=1,8
         DO 2 K=1,3
    2    A(K,J) = COOR(K,MB(J))
    3 CONTINUE 
      DO 5 J=1,12
         J1 = NUA1(J)
         J2 = NUA2(J)
         DO 4 K=1,3 
            COTE(K,J) = A(K,J2) - A(K,J1)
    4    CONTINUE
    5 CONTINUE
C     
C     ------------------------------------------------------------- 
C     CALCUL DU VOLUME : 
C     LE VOLUME EST LA SOMME DES VOLUMES DES TETRAEDRES
C        1236  1348  3768  1865  ET  1638 
C     -------------------------------------------------------------
      C16(1) = A(1,6) - A(1,1)
      C16(2) = A(2,6) - A(2,1)
      C16(3) = A(3,6) - A(3,1)
      C31(1) = A(1,1) - A(1,3)
      C31(2) = A(2,1) - A(2,3)
      C31(3) = A(3,1) - A(3,3)
      VOLUM1 =  
     +       COTE(1,1) * ( C31(2)*C16(3)    - C31(3)*C16(2)    ) 
     +    +  COTE(2,1) * ( C31(3)*C16(1)    - C31(1)*C16(3)    ) 
     +    +  COTE(3,1) * ( C31(1)*C16(2)    - C31(2)*C16(1)    ) 
      VOLUM1 = - VOLUM1  
      C81(1) = A(1,1) - A(1,8)
      C81(2) = A(2,1) - A(2,8)
      C81(3) = A(3,1) - A(3,8)
      VOLUM2 =  
     +       C31(1) * ( COTE(2,4)*C81(3) - COTE(3,4)*C81(2)    ) 
     +    +  C31(2) * ( COTE(3,4)*C81(1) - COTE(1,4)*C81(3)    ) 
     +    +  C31(3) * ( COTE(1,4)*C81(2) - COTE(2,4)*C81(1)    ) 
      VOLUM2 = - VOLUM2  
      C83(1) = A(1,3) - A(1,8)
      C83(2) = A(2,3) - A(2,8)
      C83(3) = A(3,3) - A(3,8)
      C63(1) = A(1,3) - A(1,6)
      C63(2) = A(2,3) - A(2,6)
      C63(3) = A(3,3) - A(3,6)
      VOLUM3 =  
     +       COTE(1,7) * ( C63(2)*C83(3) - C63(3)*C83(2)    ) 
     +    +  COTE(2,7) * ( C63(3)*C83(1) - C63(1)*C83(3)    ) 
     +    +  COTE(3,7) * ( C63(1)*C83(2) - C63(2)*C83(1)    ) 
      VOLUM3 = - VOLUM3  
      VOLUM4 =  
     +       C81(1) * ( C16(2)*COTE(3,5) - C16(3)*COTE(2,5)    ) 
     +    +  C81(2) * ( C16(3)*COTE(1,5) - C16(1)*COTE(3,5)    ) 
     +    +  C81(3) * ( C16(1)*COTE(2,5) - C16(2)*COTE(1,5)    ) 
      VOLUM5 =  
     +       C16(1) * ( C31(2)*C81(3) - C31(3)*C81(2)       ) 
     +    +  C16(2) * ( C31(3)*C81(1) - C31(1)*C81(3)       ) 
     +    +  C16(3) * ( C31(1)*C81(2) - C31(2)*C81(1)       ) 
      VOLUME = VOLUM1 + VOLUM2 + VOLUM3 + VOLUM4 + VOLUM5
      VOLUME = VOLUME / 6.  
      IF ( VOLUME .LE. 0. ) THEN 
         IRET =  1  
         QUAL = -1.
         RETURN
      END IF
      END
