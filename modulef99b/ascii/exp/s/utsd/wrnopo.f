      SUBROUTINE WRNOPO(NFP,NFF,NOP2,NOP4,NOP5,REFP)
C ======================================================================
C BUT : CONSTRUIRE NOPO A PARTIR D'UN FICHIER DE POINT ET UN FICHIER DE
C     FACES
C ======================================================================
C ENTREE :
C     NFP : NUMERO LOGIQUE DU FICHIER DES POINTS
C     NFF : NUMERO LOGIQUE DU FICHIER DES FACES
C     NOP2 ... 5 : TABLEAUX DE NOPO VIERGE
C SORTIE
C     NOP2 ... NOP5
C ======================================================================
C     A.GOLGOLAB INRIA AOUT 1988
C ======================================================================
C
      INTEGER NOP2(*),NOP5(*),REFP(*),NUPOI(8),REFFAC(10),REFARE(15)
      REAL NOP4(3,*)
      INTEGER INCGE(-4:8),NBREAD(2,7)
C
      DATA INCGE/4,0,0,0,0,1,2,3,5,0,6,0,7/
      DATA NBREAD/ 0,0, 0,0, 0,3, 0,4, 4,6, 5,9, 6,12 /
C
  100 FORMAT('>> WRNOPO: ELEMENT NUMERO ',I6,' INCONNU: NNO= ',I2)
      REWIND(NFP)
C
      READ(NFP,*) NPO 
      PRINT *,' FICHIER DE POINTS AVEC REFERENCES (OUI=1) ?'
      CALL LIBENT(IREFP)
C
C
      DO 1 I = 1 , NPO  
         IF ( IREFP .EQ. 1 ) THEN
            READ(NFP,*) NOP4(1,I),NOP4(2,I),NOP4(3,I),REFP(I)
         ELSE
            READ(NFP,*) NOP4(1,I),NOP4(2,I),NOP4(3,I)
            REFP(I) = 0
         END IF
    1 CONTINUE
C
      MGR = IINFO('GRAND')
      NPOI = 0
      NSEG = 0
      NTRI = 0
      NQUA = 0
      NTET = 0
      NPEN = 0
      NHEX = 0
      MNDSR = 0
      MNDSD = 0
      LPGDN = 0
      IA = 0
      READ(NFF,*) NE
      PRINT *,' FICHIER DE FACES AVEC REFERENCES (OUI=1) ?'
      CALL LIBENT(IREFF)
C
      DO 2 I = 1 , NE
         IF ( IREFF .EQ. 1 ) THEN
            READ(NFF,*) NNO,(NUPOI(J),J=1,ABS(NNO)),NDSD,
     +               (REFFAC(K),K=1,NBREAD(1,INCGE(NNO))),
     +               (REFARE(L),L=1,NBREAD(2,INCGE(NNO))) 
         ELSE
            READ(NFF,*) NNO,(NUPOI(J),J=1,ABS(NNO))
            NDSD = 1  
            DO K=1,NBREAD(1,INCGE(NNO))
               REFFAC(K) = 0
            ENDDO
            DO L=1,NBREAD(2,INCGE(NNO))
               REFARE(L) = 0
            ENDDO
         END IF
C
         MNDSD = MAX(MNDSD,NDSD)
         MAXNUM = 0
         MINNUM = MGR
C
         IF ( NNO .EQ. 3 ) THEN
C           ================
C           === TRIANGLE ===
C           ================
            NTRI = NTRI + 1
            IA = IA + 1
            NOP5(IA) = 3
            IMAE = IA+1
            IA = IA + 2
            NOP5(IA) = NDSD
            IA = IA + 1
            NOP5(IA) = NNO
            DO 3 J = 1 , NNO
               IA = IA + 1
               NOP5(IA) = NUPOI(J)
               MAXNUM = MAX(NUPOI(J), MAXNUM)
               MINNUM = MIN(NUPOI(J), MINNUM)
    3       CONTINUE
C           === LES REFERENCES ===
            DO 30 J = 1 , 3
               IF ( REFARE(J) .NE. 0 ) THEN
                  NMAE = 7
                  INING = 2
                  NBAR = 3
                  NBS = 3
                  NBFA = 0
                  GOTO 1000
               ENDIF
   30       CONTINUE
C
            DO 31 J = 1 , 3
               IF ( REFP(NUPOI(J)) .NE. 0 ) THEN
                  NMAE = 4
                  INING = 3
                  NBAR = 0
                  NBS = 3
                  NBFA = 0
                  GOTO 1000
               ENDIF
  31        CONTINUE
C
            NMAE = 0
            GOTO 1000
C
C
         ELSE IF ( NNO .EQ. -4 ) THEN
C           ==================
C           === QUADRANGLE ===
C           ==================
            NQUA = NQUA + 1
            IA = IA + 1
            NOP5(IA) = 4
            IMAE = IA+1
            IA = IA + 2
            NOP5(IA) = NDSD
            IA = IA + 1
            NOP5(IA) = 4
            DO 40 J = 1 , 4
               IA = IA + 1
               NOP5(IA) = NUPOI(J)
               MAXNUM = MAX(NUPOI(J), MAXNUM)
               MINNUM = MIN(NUPOI(J), MINNUM)
   40       CONTINUE
C           === LES REFERENCES ===
            DO 400 J = 1 , 4
               IF ( REFARE(J) .NE. 0 ) THEN
                  NMAE = 9
                  INING = 2
                  NBAR = 4
                  NBS = 4
                  NBFA = 0
                  GOTO 1000
               ENDIF
  400       CONTINUE
C
            DO 401 J = 1 , 4
               IF ( REFP(NUPOI(J)) .NE. 0 ) THEN
                  NMAE = 5
                  INING = 3
                  NBAR = 0
                  NBS = 4
                  NBFA = 0
                  GOTO 1000
               ENDIF
  401       CONTINUE
C
            NMAE = 0
            GOTO 1000
C
C
         ELSE IF ( NNO .EQ. 4 ) THEN
C           =================
C           === TETRAEDRE ===
C           =================
            NTET = NTET + 1
            IA = IA + 1
            NOP5(IA) = 5
            IMAE = IA+1
            IA = IA + 2
            NOP5(IA) = NDSD
            IA = IA + 1
            NOP5(IA) = NNO
            DO 4 J = 1 , NNO
               IA = IA + 1
               NOP5(IA) = NUPOI(J)
               MAXNUM = MAX(NUPOI(J), MAXNUM)
               MINNUM = MIN(NUPOI(J), MINNUM)
    4       CONTINUE
C           === LES REFERENCES ===
            DO 43 J = 1 , 4
               IF ( REFFAC(J) .NE. 0 ) THEN
                  NMAE = 15
                  INING = 1
                  NBFA = 4
                  NBAR = 6
                  NBS = 4
                  GOTO 1000
               ENDIF
   43      CONTINUE
C
            DO 41 J = 1 , 6
               IF ( REFARE(J) .NE. 0 ) THEN
                  NMAE = 11
                  INING = 2
                  NBFA = 0
                  NBAR = 6
                  NBS = 4
                  GOTO 1000
               ENDIF
   41       CONTINUE
C
            DO 42 J = 1 , 4
               IF ( REFP(NUPOI(J)) .NE. 0 ) THEN
                  NMAE = 5
                  INING = 3
                  NBFA = 0
                  NBAR = 0
                  NBS = 4
                  GOTO 1000
               ENDIF
   42       CONTINUE
C
            NMAE = 0
            GOTO 1000
C
C
         ELSE IF ( NNO .EQ. 6 ) THEN
C           =================
C           === PENTAEDRE ===
C           =================
            NPEN = NPEN + 1
            IA = IA + 1
            NOP5(IA) = 6
            IMAE = IA+1
            IA = IA + 2
            NOP5(IA) = NDSD
            IA = IA + 1
            NOP5(IA) = NNO
            DO 5 J = 1 , NNO
               IA = IA + 1
               NOP5(IA) = NUPOI(J)
               MAXNUM = MAX(NUPOI(J), MAXNUM)
               MINNUM = MIN(NUPOI(J), MINNUM)
    5       CONTINUE
C           === LES REFERENCES ===
            DO 51 J = 1 , 5
               IF ( REFFAC(J) .NE. 0 ) THEN
                  NMAE = 21
                  INING = 1
                  NBFA = 5
                  NBAR = 9
                  NBS = 6
                  GOTO 1000
               ENDIF
   51       CONTINUE
C
            DO 52 J = 1 , 9
               IF ( REFARE(J) .NE. 0 ) THEN
                  NMAE = 16
                  INING = 2
                  NBFA = 0
                  NBAR = 9
                  NBS = 6
                  GOTO 1000
               ENDIF
   52       CONTINUE
C
            DO 53 J = 1 , 4
               IF ( REFP(NUPOI(J)) .NE. 0 ) THEN
                  NMAE = 7
                  INING = 3
                  NBFA = 0
                  NBAR = 0
                  NBS = 6
                  GOTO 1000
               ENDIF
   53       CONTINUE
C
            NMAE = 0
            GOTO 1000
C
C
         ELSE IF ( NNO .EQ. 8 ) THEN
C           ================
C           === HEXAEDRE ===
C           ================
            NHEX = NHEX + 1
            IA = IA + 1
            NOP5(IA) = 7
            IMAE = IA+1
            IA = IA + 2
            NOP5(IA) = NDSD
            IA = IA + 1
            NOP5(IA) = 8
            DO 8 J = 1 , NNO
               IA = IA + 1
               NOP5(IA) = NUPOI(J)
               MAXNUM = MAX(NUPOI(J), MAXNUM)
               MINNUM = MIN(NUPOI(J), MINNUM)
   8        CONTINUE
C           === LES REFERENCES ===
            DO 81 J = 1 , 6
               IF ( REFFAC(J) .NE. 0 ) THEN
                  NMAE = 27
                  INING = 1
                  NBFA = 6
                  NBAR = 12
                  NBS = 8
                  GOTO 1000
               ENDIF
   81       CONTINUE
C
            DO 82 J = 1 , 12
               IF ( REFARE(J) .NE. 0 ) THEN
                  NMAE = 21
                  INING = 2
                  NBFA = 0
                  NBAR = 12
                  NBS = 8
                  GOTO 1000
               ENDIF
   82       CONTINUE
C
            DO 83 J = 1 , 8
               IF ( REFP(NUPOI(J)) .NE. 0 ) THEN
                  NMAE = 9
                  INING = 3
                  NBFA = 0
                  NBAR = 0
                  NBS = 8
                  GOTO 1000
               ENDIF
  83        CONTINUE
C
            NMAE = 0
            GOTO 1000
C
C
         ELSE IF ( NNO .EQ. 2 ) THEN
C           ================
C           === SEGMENT ====
C           ================
            NSEG = NSEG + 1
            IA = IA + 1
            NOP5(IA) = 2
            IMAE = IA+1
            IA = IA + 2
            NOP5(IA) = NDSD
            IA = IA + 1
            NOP5(IA) = NNO
            DO 21 J = 1 , NNO
               IA = IA + 1
               NOP5(IA) = NUPOI(J)
               MAXNUM = MAX(NUPOI(J), MAXNUM)
               MINNUM = MIN(NUPOI(J), MINNUM)
  21        CONTINUE
C           === LES REFERENCES ===
C
            DO 23 J = 1 , 2
               IF ( REFP(NUPOI(J)) .NE. 0 ) THEN
                  NMAE = 3
                  INING = 3
                  NBFA = 0
                  NBAR = 0
                  NBS = 2
                  GOTO 1000
               ENDIF
  23        CONTINUE
C
            NMAE = 0
            GOTO 1000
C
C
         ELSE IF ( NNO .EQ. 1 ) THEN
C           ================
C           === POINT ======
C           ================
            NPOI= NPOI + 1
            IA = IA + 1
            NOP5(IA) = 1
            IMAE = IA+1
            IA = IA + 2
            NOP5(IA) = NDSD
            IA = IA + 1
            NOP5(IA) = NNO
            DO 24 J = 1 , NNO
               IA = IA + 1
               NOP5(IA) = NUPOI(J)
               MAXNUM = MAX(NUPOI(J), MAXNUM)
               MINNUM = MIN(NUPOI(J), MINNUM)
  24        CONTINUE
C
            NMAE = 0
            GOTO 1000
C
C
C
         ELSE
            PRINT 100, I,NNO
            GOTO 2
         ENDIF
C
 1000    CONTINUE
C        === LES REFERENCES ===
         NOP5(IMAE) = NMAE
         LPGDN = MAX(LPGDN, MAXNUM-MINNUM+1)
         IF ( NMAE .EQ. 0 ) GOTO 2
         IA = IA + 1
         NOP5(IA) = INING
         DO 1001 J = 1 , NBFA
            IA = IA + 1
            NOP5(IA) = REFFAC(J)
            MNDSR = MAX(MNDSR,REFFAC(J))
 1001    CONTINUE
C
         DO  1002 J = 1, NBAR
            IA = IA + 1
            NOP5(IA) = REFARE(J)
            MNDSR = MAX(MNDSR,REFARE(J))
 1002    CONTINUE
C
         DO 1003 J = 1, NBS
            IA = IA + 1
            NOP5(IA) = REFP(NUPOI(J))
            MNDSR = MAX(MNDSR,NOP5(IA))
 1003    CONTINUE
C
    2 CONTINUE
C
      NOP2(1) = 3
      NOP2(2) = MNDSR
      NOP2(3) = MNDSD
      NOP2(4) = 1
      NOP2(5) = NE
      NOP2(6) = NPOI
      NOP2(7) = NSEG
      NOP2(8) = NTRI
      NOP2(9) = NQUA
      NOP2(10) = NTET
      NOP2(11) = NPEN
      NOP2(12) = NHEX
      NOP2(13) = 0
      NOP2(14) = 0
      NOP2(15) = NPO
      NOP2(16) = 0
      NOP2(17) = 0
      NOP2(18) = 0
      NOP2(19) = 0
      NOP2(20) = 0
      NOP2(21) = 0
      NOP2(22) = NPO
      NOP2(23) = 2
      NOP2(24) = LPGDN
      NOP2(25) = 0
      NOP2(26) = IA
      NOP2(27) = 1
      END
