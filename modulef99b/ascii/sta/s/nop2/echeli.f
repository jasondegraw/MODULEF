      SUBROUTINE ECHELI(COEF,PT,NP,CENSC,RAYSC,CADR)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : NORMALISE LES PTDONNEES
C     ---
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEURS : PL G  E S  INRIA 1988
C     ..................................................................
      REAL DELTA,CADR,RAYSC,COEF(2,2),COEFS(2,2)
      REAL PT(2,*)
      REAL XMAX,YMAX,XMIN,YMIN,CENSC(2),COEFI(2,2)
      REAL DELTAX,DELTAY
      INTEGER PRECIS
      PARAMETER(PRECIS=2**24-1)
      COMMON /BOITEV/XMIN,XMAX,YMIN,YMAX,COEFI
  100 FORMAT(' ** ECHELI : NORMALISATION DES COORDONNES DE 0 A ',I12)   #F
  101 FORMAT(' ** ECHELI : DX ET DY DE LA BOITE ',E15.7,E15.7)          #F
  102 FORMAT(' ** ECHELI : COEFS ',4E15.7)                              #F
  103 FORMAT(' ** ECHELI : COEFFICIENTS DE NORMALISATION ',4E15.7)      #F
  104 FORMAT(' ** ECHELI : ON NE RENORMALISE PAS ')                     #F
C 100 FORMAT(' ** ECHELI : SCALING OF COORDINATES FROM 0 TO ',I12)      #GB
C 101 FORMAT(' ** ECHELI : DX AND DY OF THE BOX ',E15.7,E15.7)          #GB
C 102 FORMAT(' ** ECHELI : COEFS ',4E15.7)                              #GB
C 103 FORMAT(' ** ECHELI : SCALING FACTORS ',4E15.7)                    #GB
C 104 FORMAT(' ** ECHELI : NO SCALING ')                                #GB
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
C
      CADRAY = CADR * RAYSC
      XMAX = CENSC(1) + CADRAY
      XMIN = CENSC(1) - CADRAY
      YMAX = CENSC(2) + CADRAY
      YMIN = CENSC(2) - CADRAY
      DELTAX = XMAX - XMIN
      DELTAY = YMAX - YMIN
C     ------------------------------------------------------------------
C     ------      LA BOITE EST COMPOSEE DES 4 PREMIERS POINTS   --------
C     ------------------------------------------------------------------
      PT(1,1) = XMIN
      PT(2,1) = YMIN
      PT(1,2) = XMAX
      PT(2,2) = YMIN
      PT(1,3) = XMAX
      PT(2,3) = YMAX
      PT(1,4) = XMIN
      PT(2,4) = YMAX
C     ------------------------------------------------------------------
C     CALCUL DES COEF DE NORMALISATION DES PTDONNPES ENTRE 0 ET PRECIS
C     ------------------------------------------------------------------
      DELTA = MAX(DELTAX,DELTAY)
      COEF(1,1) = 1.
      COEF(2,1) = 0.
      COEF(1,2) = 1.
      COEF(2,2) = 0.
      IF ( DELTA .LE. PRECIS/2-1024 .OR. DELTA .GE. PRECIS+64 ) THEN
         COEFS(1,1) =   PRECIS / DELTA
         COEFS(2,1) = - XMIN*PRECIS / DELTA
         COEFS(1,2) =   PRECIS / DELTA
         COEFS(2,2) = - YMIN*PRECIS / DELTA
C
         COEF(1,1) = COEF(1,1)*COEFS(1,1)
         COEF(2,1) = COEFS(1,1)*COEF(2,1)+COEFS(2,1)
         COEF(1,2) = COEF(1,2)*COEFS(1,2)
         COEF(2,2) = COEFS(1,2)*COEF(2,2)+COEFS(2,2)
         COEFI(1,1) = COEF(1,1)
         COEFI(2,1) = COEF(2,1)
         COEFI(1,2) = COEF(1,2)
         COEFI(2,2) = COEF(2,2)
         IF ( IMPRE .GE. 4 ) THEN
            WRITE(IMPRIM,100) PRECIS
            WRITE(IMPRIM,101) DELTAX,DELTAY
            WRITE(IMPRIM,102) COEFS
            WRITE(IMPRIM,103) COEF
         END IF
         DO 1 I=1,NP
            DO 1 J=1,2
               PT(J,I)    =  COEFS(1,J)*PT(J,I) + COEFS(2,J)
    1    CONTINUE
         RETURN
      ELSE
         COEFI(1,1) = 1.
         COEFI(1,2) = 1.
         COEFI(2,1) = 0.
         COEFI(2,2) = 0.
      END IF
      IF ( IMPRE .GE. 4 )    WRITE(IMPRIM,104)   
      END
