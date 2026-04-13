      SUBROUTINE GENOEL(IPE,GEO3,GEO4,GEO5,GEO7,NOP5,NBMOT,NCGE,LPGDNE,
     +                   NDSDE,NDSRE,EFRONT)
C ======================================================================
C BUT : CONSTRUIRE UN ELEMENT DANS LE FORMAT NOPO A PARTIR DE GEOM
C ======================================================================
C ENTREE :
C     IPE : POINTEUR DANS GEO3 DE L'ELEMENT CONSIDERE
C     GEO3 ... GEO5 & GEO7 : LA SD GEOM
C SORTIE :
C     IPE : POINTEUR MIS A JOUR SUR L'ELEMENT SUIVANT
C     NOP5(1:NBMOT) : TABLEAU DESCRIPTIF DE L'ELEMENT FORMAT NOPO
C     NCGE : CODE DE LA GEOMETRIE DE L'ELEMENT
C     LPGDNE : PLUS GRANDE DIFFERENCE DE NUMEROTATION ENTRE LES NOEUDS
C              DE L'ELEMENT CONSIDERE
C     NDSDE : NUMERO DE SOUS DOMAINE DE L'ELEMENT
C     NDSRE : MAXIMUM DES NUMEROS DE REFERENCES DE L'ELEMENT
C     EFRONT = 1 SI ELEMENT FRONTALIER
C            = 0 SINON
C ======================================================================
C   ARDESHIR GOLGOLAB INRIA MAI 1988
C ======================================================================
C
      INTEGER GEO3(*),GEO4(*),GEO5(3,*),GEO7(*),NOP5(*),EFRONT,NONO(20),
     +NUAR(20),BIDON(2),NREFAR(20),NREFAC(20),NONOE(20),NUARE(20),
     +IPFA(6)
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
      MINNUM = IINFO('GRAND')
      MAXNUM = 0
      NBFE = GEO3(IPE)
      INING = 0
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
      NDSDE = GEO3(IPE+NBFE+1)
      NDSRE = 0
      EFRONT = 0
C
      IF ( NCGE .EQ. 3 ) THEN
C        ===============================================================
C        === TRIANGLE P1 ===============================================
C        ===============================================================
         IPF = GEO3(IPE+1)
         CALL COORPF(IPF,GEO4,GEO5,BIDON,NONO,NNO,NUAR,NCGF)
         IPF = ABS(IPF)
         IF ( GEO4(IPF+1) .GT. 0 ) EFRONT = 1
         NREFAC(1) = GEO4(IPF+5)
C        === TRANSFERT DE NUMERO DE SD ===
         IF ( NREFAC(1) .NE. 0 ) NDSDE = NREFAC(1)
         NDSRE = NREFAC(1)
         DO 2 I = 1 , 3
            NREFAR(I) = GEO5(3,NUAR(I))
    2    CONTINUE
         IF ( NREFAR(1) .NE. 0 .OR. NREFAR(2).NE. 0 .OR.
     +        NREFAR(3) .NE. 0 ) THEN
            INING = 2
            DO 1 I = 1 , 3
               NDSRE = MAX(NDSRE,NREFAR(I))
    1       CONTINUE
         ENDIF
C
         DO 3 I = 1 , 3
            IF ( GEO7(ABS(NONO(I))) .NE. 0 ) THEN
               IF ( INING .EQ. 0 ) INING = 3
               NDSRE = MAX( NDSRE , GEO7(ABS(NONO(I))) )
            ENDIF
    3    CONTINUE
C
         NOP5(1) = NCGE
         IF ( INING .EQ. 0 ) NMAE = 0
         IF ( INING .EQ. 2 ) NMAE = 6 + 1
         IF ( INING .EQ. 3 ) NMAE = 3 + 1
         NOP5(2) = NMAE
         NOP5(3) = NDSDE
         NOP5(4) = NNO
         DO 4 I = 1 , 3
            NOP5(I+4) = NONO(I)
            MAXNUM = MAX(NONO(I), MAXNUM)
            MINNUM = MIN(NONO(I), MINNUM)
    4    CONTINUE
         LPGDNE = MAXNUM - MINNUM + 1
         NBMOT = 7
         IF ( NMAE .NE. 0 ) THEN
            NOP5(8) = INING
            NBMOT = 8
            IF ( INING .EQ. 2 ) THEN
               CALL TRTATA(NREFAR,NOP5(9),3)
               NBMOT = NBMOT + 3
            ENDIF
            IF ( INING .EQ. 2 .OR. INING .EQ. 3 ) THEN
               DO 5 I = 1 , 3
                  NBMOT = NBMOT + 1
                  NOP5(NBMOT) = GEO7( ABS(NONO(I)))
    5          CONTINUE
            ENDIF
         ENDIF
         IPE = IPE + 3
         RETURN
C
C
      ELSE IF ( NCGE .EQ. 4 ) THEN
C        ===============================================================
C        === QUADRANGLE Q1 =============================================
C        ===============================================================
         IPF = GEO3(IPE+1)
         CALL COORPF(IPF,GEO4,GEO5,BIDON,NONO,NNO,NUAR,NCGF)
         IPF = ABS(IPF)
         IF ( GEO4(IPF+1) .GT. 0 ) EFRONT = 1
         NREFAC(1) = GEO4(IPF+6)
C        === TRANSFERT DE NUMERO DE SD ===
         IF ( NREFAC(1) .NE. 0 ) NDSDE = NREFAC(1)
         NDSRE = NREFAC(1)
         DO 42 I = 1 , 4
            NREFAR(I) = GEO5(3,NUAR(I))
   42    CONTINUE
         IF ( NREFAR(1) .NE. 0 .OR. NREFAR(2).NE. 0 .OR.
     +        NREFAR(3) .NE. 0 .OR. NREFAR(4).NE. 0 ) THEN
            INING = 2
            DO 41 I = 1 , 4
               NDSRE = MAX(NDSRE,NREFAR(I))
   41       CONTINUE
         ENDIF
C
         DO 43 I = 1 , 3
            IF ( GEO7(ABS(NONO(I))) .NE. 0 ) THEN
               IF ( INING .EQ. 0 ) INING = 3
               NDSRE = MAX( NDSRE , GEO7(ABS(NONO(I))) )
            ENDIF
   43    CONTINUE
C
         NOP5(1) = NCGE
         IF ( INING .EQ. 0 ) NMAE = 0
         IF ( INING .EQ. 2 ) NMAE = 8 + 1
         IF ( INING .EQ. 3 ) NMAE = 4 + 1
         NOP5(2) = NMAE
         NOP5(3) = NDSDE
         NOP5(4) = NNO
         DO 44 I = 1 , 4
            NOP5(I+4) = NONO(I)
            MAXNUM = MAX(NONO(I), MAXNUM)
            MINNUM = MIN(NONO(I), MINNUM)
   44    CONTINUE
         LPGDNE = MAXNUM - MINNUM + 1
         NBMOT = 8
         IF ( NMAE .NE. 0 ) THEN
            NOP5(9) = INING
            NBMOT = 9
            IF ( INING .EQ. 2 ) THEN
               CALL TRTATA(NREFAR,NOP5(10),4)
               NBMOT = NBMOT + 4
            ENDIF
            IF ( INING .EQ. 2 .OR. INING .EQ. 3 ) THEN
               DO 45 I = 1 , 4
                  NBMOT = NBMOT + 1
                  NOP5(NBMOT) = GEO7( ABS(NONO(I)))
   45          CONTINUE
            ENDIF
         ENDIF
         IPE = IPE + 3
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
         DO 8 I = 1 , 4
            NREFAC(I) = GEO4(ABS(IPFA(I))+5)
    8    CONTINUE
         NDSDE = GEO3(IPE+5)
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
         NREFAC(1) = GEO4(ABS(IPFA(1))+5)
         NREFAC(2) = GEO4(ABS(IPFA(2))+6)
         NREFAC(3) = GEO4(ABS(IPFA(3))+6)
         NREFAC(4) = GEO4(ABS(IPFA(4))+5)
         NREFAC(5) = GEO4(ABS(IPFA(5))+6)
C
         NDSDE = GEO3(IPE+6)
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
         NREFAC(1) = GEO4(ABS(IPFA(1))+6)
         NREFAC(2) = GEO4(ABS(IPFA(2))+6)
         NREFAC(3) = GEO4(ABS(IPFA(3))+6)
         NREFAC(4) = GEO4(ABS(IPFA(4))+6)
         NREFAC(5) = GEO4(ABS(IPFA(5))+6)
         NREFAC(6) = GEO4(ABS(IPFA(6))+6)
C
         NDSDE = GEO3(IPE+7)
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
      NMAE = 0
      NOP5(1) = NCGE
      NOP5(3) = NDSDE
      NOP5(4) = NPO
      DO 50 I = 1, NPO
         NOP5(I+4) = NONOE(I)
         MAXNUM = MAX(MAXNUM,NONOE(I))
         MINNUM = MIN(MINNUM,NONOE(I))
   50 CONTINUE
      LPGDNE = MAXNUM - MINNUM + 1
      IP = NPO + 4
C
      INING = 0
      DO 12 I = 1 , NBFE
         IF ( NREFAC(I) .NE. 0 ) INING = 1
   12 CONTINUE
C
      DO 13 I = 1 , NBARET
         NREFAR(I) = GEO5(3,NUARE(I))
         IF ( INING.EQ. 0 .AND. NREFAR(I) .NE. 0 ) INING = 2
   13 CONTINUE
C
      IF ( INING .EQ. 0 ) THEN
         DO 14 I = 1 , NPO
            IF ( GEO7(NONOE(I)) .NE. 0 ) THEN
               INING = 3
               GOTO 15
            ENDIF
   14    CONTINUE
      ENDIF
   15 CONTINUE
C
      IP = IP + 1
      NOP5(IP) = INING
      NDSRE = NREFAC(1)
      IF ( INING .EQ. 1 ) THEN
         DO 16 I = 1 , NBFE
            IP = IP + 1
            NMAE = NMAE + 1
            NOP5(IP) = NREFAC(I)
            NDSRE = MAX(NDSRE,NREFAC(I))
   16    CONTINUE
      ENDIF
      IF ( INING.EQ.2 .OR. INING.EQ.1 ) THEN
         DO 17 I = 1 , NBARET
            IP = IP + 1
            NMAE = NMAE + 1
            NOP5(IP) = NREFAR(I)
            NDSRE = MAX(NDSRE, NREFAR(I))
   17    CONTINUE
      ENDIF
      IF ( INING.EQ.1 .OR. INING.EQ.2 .OR. INING.EQ.3 ) THEN
         DO 18 I = 1 , NPO
            IP = IP + 1
            NMAE = NMAE + 1
            NOP5(IP) = GEO7(NONOE(I))
            NDSRE = MAX(NDSRE, NOP5(IP))
   18    CONTINUE
      ENDIF
C
      NMAE = NMAE + 1
      IF ( NMAE .EQ. 1 ) NMAE = 0
      NOP5(2) = NMAE
      NBMOT = IP
      IF ( NMAE .EQ. 0 ) NBMOT = NBMOT - 1
      IPE = IPE + NBFE + 2
C
      END
