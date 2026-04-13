      SUBROUTINE COOREL(IPE,GEO3,GEO4,GEO5,NCGE,IPFA,NBFE,NUARE,
     +NBARET,NONOE,NPO,EFRONT)
C ======================================================================
C BUT : RNVOIE LES CARACTERISTIQUES D'UN ELEMENT
C ======================================================================
C ENTREE :
C     IPELEM : POINTEUR DANS GEO3 DE L'ELEMENT
C     GEO3 ... GEO5
C SORTIE :
C     NCGE : CODE DE LA GEOMETRIE DE L'ELEMENT
C     IPFA(1:NBFACE) = POINTEUR SUR LES FACES DANS GEO4
C     NUAR(1:NBARET) = NUMEROS DES ARETES
C     NONOE(1:NPO) = NUMEROS DES POINTS
C     EFRONT = 1 SI ELEMENT FRONTALIER
C              0 SINON
C ======================================================================
C     ARDESHIR GOLGOLAB    INRIA JUIN 1988
C ======================================================================
C
      INTEGER GEO3(*),GEO4(*),GEO5(3,*),IPFA(*)
      INTEGER EFRONT,NONOE(20),NUAR(20),BIDON(2),NREFAR(20),NREFAC(20),
     +NUARE(20)
      INTEGER NPTET(3,4),NATET(2,6),NPPENT(3,6),NAPENT(2,9),NPHEX(3,8),
     +        NAHEX(2,12)
      EXTERNAL INTER2,INTER3
      DATA NATET / 1,3, 1,4, 1,2, 2,3, 3,4, 2,4 /
      DATA NPTET / 1,2,3, 1,3,4, 1,2,4, 2,3,4 /
      DATA NAPENT / 1,3, 1,5, 1,2, 2,3, 3,5, 2,5, 3,4, 5,4, 2,4 /
      DATA NPPENT / 1,2,3, 1,3,5, 1,2,5, 2,3,4, 3,4,5, 2,4,5 /
      DATA NAHEX / 1,3, 1,5, 1,6, 1,2, 2,3, 3,5, 5,6, 6,2, 3,4, 5,4,
     +             6,4, 2,4 /
      DATA NPHEX / 1,2,3, 1,3,5, 1,5,6, 1,2,6, 2,3,4, 3,4,5, 4,5,6,
     +             2,4,6 /
C
      NBFE = GEO3(IPE)
C
      IF ( NBFE .EQ. 1 ) THEN
         IPF = ABS( GEO3(IPE+1) )
         NBRAR = ABS( GEO4(IPF+1) )
         IF ( NBRAR .EQ. 3 ) THEN
            NCGE = 3
            NBARET = 3
            NPO = 3
         ELSE IF ( NBRAR .EQ. 4 ) THEN
            NCGE = 4
            NBARET = 4
            NPO = 4
         ELSE
            CALL TILT
         ENDIF
      ELSE IF ( NBFE .EQ. 4 ) THEN
         NCGE = 5
         NBARET = 6
         NPO = 4
      ELSE IF ( NBFE .EQ. 5 ) THEN
         NCGE = 6
         NBARET = 9
         NPO = 6
      ELSE IF ( NBFE .EQ. 6 ) THEN
         NCGE = 7
         NBARET = 12
         NPO = 8
      ELSE
         CALL TILT
      ENDIF
C
C      NDSDE = GEO3(IPE+NBFE+1)    OPTIM
C      NDSRE = 0
      EFRONT = 0
C
      IF ( NCGE .EQ. 3 ) THEN
C        ===============================================================
C        === TRIANGLE P1 ===============================================
C        ===============================================================
         IPF = GEO3(ABS(IPE)+ 1)
         CALL COORPF(IPF,GEO4,GEO5,BIDON,NONOE,NPO,NUARE,NCGF)
         IPF = ABS(IPF)
         IPFA(1) = IPF
         IF ( GEO4(IPF+1) .GT. 0 ) EFRONT = 1
C
         RETURN
C
C
      ELSE IF ( NCGE .EQ. 4 ) THEN
C        === QUADRANGLE Q1 ===
         CALL COORPF(IPF,GEO4,GEO5,BIDON,NONOE,NPO,NUARE,NCGF)
         IPF = ABS(IPF)
         IPFA(1) = IPF
         IF ( GEO4(IPF+1) .GT. 0 ) EFRONT = 1
         RETURN
C
C
      ELSE IF ( NCGE .EQ. 5 ) THEN
C        ===============================================================
C        === TERAEDRE P1 ===============================================
C        ===============================================================
         IPFA(1) = GEO3(IPE+1)
         IPFA(2) = GEO3(IPE+2)
         IPFA(3) = GEO3(IPE+3)
         IPFA(4) = GEO3(IPE+4)
         DO 6 I = 1 , 4
            IF ( GEO4(ABS(IPFA(I))+1) .GT. 0 ) THEN
               EFRONT = 1
               GOTO 7
            ENDIF
    6    CONTINUE
    7    CONTINUE
C
C        === LES ARETES :
         DO 9 I = 1 , 6
            NUARE(I) = INTER2(ABS(IPFA(NATET(1,I))),
     +                        ABS(IPFA(NATET(2,I))),GEO4)
    9    CONTINUE
C        === LES POINTS
         DO 10 I = 1 , 4
            NONOE(I) = INTER3(IPFA(NPTET(1,I)), IPFA(NPTET(2,I)),
     +                       IPFA(NPTET(3,I)), GEO4,GEO5 )
   10    CONTINUE
C
         GOTO 100
C
C
      ELSE IF ( NCGE .EQ. 6 ) THEN
C        ===============================================================
C        === PENTAEDRE P1 ==============================================
C        ===============================================================
C
         IPFA(1) = GEO3(IPE+1)
         IPFA(2) = GEO3(IPE+2)
         IPFA(3) = GEO3(IPE+3)
         IPFA(4) = GEO3(IPE+4)
         IPFA(5) = GEO3(IPE+5)
         DO 20 I = 1 , 5
            IF ( GEO4(ABS(IPFA(I))+1) .GT. 0 ) THEN
               EFRONT = 1
               GOTO 21
            ENDIF
   20    CONTINUE
   21    CONTINUE
C
C        === LES ARETES :
         DO 22 I = 1 , 9
            NUARE(I) = INTER2(ABS(IPFA(NAPENT(1,I))),
     +                        ABS(IPFA(NAPENT(2,I))),GEO4)
   22    CONTINUE
C        === LES POINTS
         DO 23 I = 1 , 6
            NONOE(I) = INTER3(IPFA(NPPENT(1,I)), IPFA(NPPENT(2,I)),
     +                       IPFA(NPPENT(3,I)), GEO4,GEO5 )
   23    CONTINUE
C
         GOTO 100
C
C
      ELSE IF ( NCGE .EQ. 7 ) THEN
C        ===============================================================
C        === HEXAEDRE P1 ===============================================
C        ===============================================================
C
         IPFA(1) = GEO3(IPE+1)
         IPFA(2) = GEO3(IPE+2)
         IPFA(3) = GEO3(IPE+3)
         IPFA(4) = GEO3(IPE+4)
         IPFA(5) = GEO3(IPE+5)
         IPFA(6) = GEO3(IPE+6)
         DO 32 I = 1 , 6
            IF ( GEO4(ABS(IPFA(I))+1) .GT. 0 ) THEN
               EFRONT = 1
               GOTO 33
            ENDIF
   32    CONTINUE
   33    CONTINUE
C
C        === LES ARETES :
         DO 35 I = 1 , 12
            NUARE(I) = INTER2(ABS(IPFA(NAHEX(1,I))),
     +                        ABS(IPFA(NAHEX(2,I))),GEO4)
   35    CONTINUE
C        === LES POINTS
         DO 36 I = 1 , 8
            NONOE(I) = INTER3(IPFA(NPHEX(1,I)), IPFA(NPHEX(2,I)),
     +                       IPFA(NPHEX(3,I)), GEO4,GEO5 )
   36    CONTINUE
C
         GOTO 100
C
C
      ELSE
         CALL TILT
      ENDIF
C
C ======================================================================
C === COSTRUCTION DU TABLEAU DE L'ELEMENT ==============================
C ======================================================================
  100 CONTINUE
C
      END
