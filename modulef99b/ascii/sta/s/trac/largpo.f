      SUBROUTINE LARGPO(GEO2,GEO3,GEO4,GEO5,LSSD)
C ======================================================================
C BUT: ELARGIR LA DEFINITION DE LA "PEAU" EN TENANT COMPTE DES FACE
C     INTERNES REFERENCEES ET DES FACES INTERFACE DE 2 SD
C     EN PRIME SI L'ELEMENT EST SURFACIQUE LE NUMERO DE SOUS DOMAINE
C     SERA TRANSFORME EN NUMERO DE REFERENCE DE FACE
C ======================================================================
C
C ======================================================================
C     A.GOLGOLAB INRIA NOV.1988
C ======================================================================
      INTEGER GEO2(*),GEO3(*),GEO4(*),GEO5(3,*),LSSD(2,*)
      LOGICAL FACFRO,FACINT
C
      NBF = GEO2(4)
      NBVOL = GEO2(5)
      NBAF = GEO2(12)
      NBFF = GEO2(13)
      IAGEO3 = 1
      DO 10 I = 1 , NBF
         LSSD(1,I) = 0
         LSSD(2,I) = 0
   10 CONTINUE
C
      DO 1 I = 1 , NBVOL
         NBFE = GEO3(IAGEO3)
         NDSD = GEO3(IAGEO3+NBFE+1)
         IF ( NBFE .EQ. 1 ) THEN
C           === ELEMENT SURFACIQUE ===
            IPF = ABS(GEO3(IAGEO3+1))
            NBRAR = ABS(GEO4(IPF+1))
            GEO4(IPF+NBRAR+2) = NDSD
         ENDIF
C
         DO 2 J = IAGEO3+1 , IAGEO3+NBFE
            IPF = ABS(GEO3(J))
            NUFAC = GEO4(IPF)
            NBRAR = GEO4(IPF+1)
            FACFRO = .FALSE.
C           === NUMERO DE SOUS DOMAINE
            IF ( LSSD(1,NUFAC) .EQ. 0 ) THEN
               LSSD(1,NUFAC) = NDSD
C               FACINT = .FALSE.    OPTIMISEUR
            ELSE
               LSSD(2,NUFAC) = NDSD
               IF ( LSSD(1,NUFAC) .NE. NDSD ) THEN
                  FACFRO = .TRUE.
C                  FACINT = .FALSE.   OPTIMISEUR
C               ELSE
C                  FACINT = .TRUE.
               ENDIF
            ENDIF
C           === NUMERO DE REFERENCE
            IREF = GEO4(IPF+ABS(NBRAR)+2)
            IF ( IREF .GT. 0 ) FACFRO = .TRUE.
C
            IF ( NBRAR .LT. 0  .AND. FACFRO ) THEN
C              === LA FACE EST INTERNE MAIS DOIT ETRE CONSIDERE COMME
C              === ETANT UNE FACE FRONTIERE:
               NBFF = NBFF + 1
               GEO4(IPF+1) = ABS(NBRAR)
               DO 3 K = 1 , ABS(NBRAR)
                  NARET = ABS(GEO4(IPF+1+K))
                  IP =  GEO5(1,NARET)
                  IF ( IP .LT. 0 ) THEN
                     NBAF = NBAF + 1
                     GEO5(1,NARET) = ABS(IP)
                  ENDIF
    3          CONTINUE
C
C            ELSE IF (NBRAR.GT.0 .AND. FACINT ) THEN
C               GEO4(IPF+1) = -NBRAR
C               NBFF = NBFF - 1
C              ** LE NOMBRE D'ARETE FRONTIERES N'EST PAS MIS A JOUR !!
            ENDIF
    2    CONTINUE
        IAGEO3 = IAGEO3+NBFE+2
    1 CONTINUE
C
      GEO2(12) = NBAF
      GEO2(13) = NBFF
      END
