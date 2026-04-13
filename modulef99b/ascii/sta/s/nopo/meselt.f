      SUBROUTINE MESELT(COOR,SIMP,I,QUAL,VOLUME,IRET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MESURER LA QUALITE DU TETRAEDRE I
C  ---   CALCULER AU PASSAGE LE VOLUME
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C COOR : COORDONNEES DES POINTS
C SIMP : NUMEROS DES SOMMETS DES ELEMENTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE 1989
C  ...................................................................
      DIMENSION COOR(3,*)
      INTEGER SIMP(4,*)
      DIMENSION COTE(3,6),C(6),A(3,4)
      INTEGER MB(4),NUA1(6),NUA2(6),S3(3)
      INTEGER NFACE(3,4) 
      DIMENSION X(3),Y(3),Z(3),W1(3),W2(3)
C     ---  LES SOMMETS LOCAUX DES 6 ARETES :
      DATA NUA1/ 1, 2, 3, 1, 2, 3/
      DATA NUA2/ 2, 3, 1, 4, 4, 4/
C     ---   LES SOMMETS LOCAUX DES 4 FACES :
      DATA NFACE /1,3,2,  1,4,3,  1,2,4,  2,3,4 /
C     --------------------------------------------------------
C     ------   COEFFICIENT DE NORMALISATION :  ALPHA    ------
C     ---   ===> QUALITE D'UN TETRAEDRE EQUILATERAL = 1.   ---
C     --------------------------------------------------------
      ALPHA = SQRT(2.) / ( 4. * SQRT(3.) ) 
C     
      IRET = 0
      DO 1 J=1,4
         MB(J) = SIMP(J,I)
    1 CONTINUE
      IF ( MB(1) .LE. 0 ) THEN
         QUAL = 0.
         RETURN
      END IF
      DO 3 J=1,4
         DO 2 K=1,3
    2    A(K,J) = COOR(K,MB(J))
    3 CONTINUE 
      DO 5 J=1,6
         J1 = NUA1(J)
         J2 = NUA2(J)
         DO 4 K=1,3 
            COTE(K,J) = A(K,J2) - A(K,J1)
    4    CONTINUE
    5 CONTINUE
C     
      VOLUME =  
     +       COTE(1,1) * ( COTE(2,3)*COTE(3,4) - COTE(3,3)*COTE(2,4) ) 
     +    +  COTE(2,1) * ( COTE(3,3)*COTE(1,4) - COTE(1,3)*COTE(3,4) ) 
     +    +  COTE(3,1) * ( COTE(1,3)*COTE(2,4) - COTE(2,3)*COTE(1,4) ) 
      VOLUME = - VOLUME
      VOLUME = VOLUME / 6.
      IF ( VOLUME .LE. 0. ) THEN 
         IRET =  1  
         QUAL = -1.
         RETURN
      END IF
      DO 6 J=1,6
         C(J) = COTE(1,J)**2 + COTE(2,J)**2  + COTE(3,J)**2 
         C(J) = SQRT( C(J) )
    6 CONTINUE 
C     
      SURFAC = 0.
      DO 8 IFA=1,4
         S3(1) = NFACE(1,IFA)
         S3(2) = NFACE(2,IFA)
         S3(3) = NFACE(3,IFA) 
         DO 7 L=1,3 
            INDIC = S3(L)
            X(L) = A(1,INDIC)  
            Y(L) = A(2,INDIC)  
            Z(L) = A(3,INDIC)  
    7    CONTINUE 
         W1(1) = X(2) - X(1)
         W2(1) = X(3) - X(1)
         W1(2) = Y(2) - Y(1)
         W2(2) = Y(3) - Y(1)
         W1(3) = Z(2) - Z(1)
         W2(3) = Z(3) - Z(1)
C        
         V1 = W1(2) * W2(3) - W2(2) * W1(3)
         V2 = W1(3) * W2(1) - W2(3) * W1(1)
         V3 = W1(1) * W2(2) - W2(1) * W1(2)
         SURFAC = SURFAC + 0.5 * SQRT(V1*V1+V2*V2+V3*V3) 
    8 CONTINUE 
C
      COTMAX = MAX( C(1), C(2), C(3), C(4), C(5), C(6) )
      RINS   = 3. * VOLUME / SURFAC 
      QUAL   = ALPHA * COTMAX / RINS 
      END
