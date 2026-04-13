      SUBROUTINE RECOT4(NOP41,NP1,NOP42,NP2,NTYCOO,NCOMP,NOP43,NTPOC,
     +            IEB,B21,B22,B23,B41,DB41,B42,DB42,B43,DB43,
     +            NFB1,NFB2,NFBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECOLLER LES TABLEAUX NOP4 ET B4 SI IEB = 1
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.GEORGE
C  ...................................................................
      DIMENSION NOP41(*),NOP42(*),NOP43(*),NTPOC(NP2)
      INTEGER B21(*),B22(*),B23(*)
      DIMENSION B41(*),B42(*),B43(*)
      DOUBLE PRECISION DB41(*),DB42(*),DB43(*)
  100 FORMAT(' %% ERREUR RECOT4 : B1 ET B2 NON COMPATIBLE')
      IMPRIM = IINFO('IMPRIMANTE')
C     ---   MAILLAGE 1   ---
      CALL TYPMOT(NTYCOO,NBREMO)
      LONG = NP1 * NCOMP * NBREMO
      DO 1 J=1,LONG
         NOP43(J) = NOP41(J)
    1 CONTINUE
C     ---   MAILLAGE 2 ( POINTS NON COMMUNS )  ---
      NCOMPS = NCOMP
      NCOMP = NCOMP * NBREMO
      INEW = NP1
      DO 3 IP = 1,NP2
C        ---   IP EST-IL UN POINT COMMUN ?  ---
         IF ( NTPOC(IP) .EQ. 0 ) THEN
C              NON
            INEW = INEW + 1
            I42 = NCOMP * (IP - 1 ) + 1
            I43 = NCOMP * (INEW - 1 ) + 1
            DO 2 J=1,NCOMP
               NOP43(I43+J-1) = NOP42(I42+J-1)
    2       CONTINUE
         END IF
    3 CONTINUE
      NCOMP = NCOMPS
C
      IF ( IEB .EQ. 1 ) THEN
         MULT  = 1
         NTYP   = B21(1)
         NBBLO1 = B21(8)
         ND1    = B21(9)
         NTDL1  = B21(10)
         NTDL2  = B22(10)
         NTDLS  = B23(10)
         IF ( NTYP .EQ. 5 ) MULT = 2
         DO 29 K=1,NBBLO1
            IF ( NTYP .EQ. 2 ) THEN
                READ (NFB1) LE,(B41(J),J=1,LE)
            ELSE
                READ (NFB1) LE,(DB41(J),J=1,LE/2)
            END IF
            IF ( NFB1 .EQ. NFB2) THEN
               IF ( NTDL1 .NE. NTDL2 ) THEN
                  WRITE(IMPRIM,100)
                  STOP
               END IF
               LTDL1  = MULT * NTDL1
               IF ( NTYP .EQ. 2 ) THEN
                  DO 21 J=1,LTDL1
                     B42(J) = B41(J)
   21             CONTINUE
               ELSE
                  DO 22 J=1,LTDL1
                     DB42(J) = DB41(J)
   22             CONTINUE
               END IF
            ELSE
               IF ( NTYP .EQ. 2 ) THEN
                  READ (NFB2) LE,(B42(J),J=1,LE)
               ELSE
                  READ (NFB2) LE,(DB42(J),J=1,LE/2)
               END IF
            END IF
            IF ( NTYP .EQ. 2 ) THEN
C              ---   SOLUTION SUR MAILLAGE 1   ---
               DO 23 J=1,NTDL1
                  B43(J) = B41(J)
   23          CONTINUE
C              ---   SUR MAILLAGE 2 ( POINTS NON COMMUNS )  ---
               INEW = NTDL1 / ND1
               DO 25 IP = 1,NP2
C                  ---   IP EST-IL UN POINT COMMUN ?  ---
                  IF ( NTPOC(IP) .EQ. 0 ) THEN
C                    NON
                     INEW = INEW + 1
                     I42 = ND1 * (IP - 1 ) + 1
                     I43 = ND1 * (INEW - 1 ) + 1
                     DO 24 J=1,ND1
                        B43(I43+J-1) = B42(I42+J-1)
   24                CONTINUE
                  END IF
   25          CONTINUE
            ELSE
C              ---   SOLUTION SUR MAILLAGE 1   ---
               DO 26 J=1,NTDL1
                  DB43(J) = DB41(J)
   26          CONTINUE
C              ---   SUR MAILLAGE 2 ( POINTS NON COMMUNS )  ---
               INEW = NTDL1 / ND1
               DO 28 IP = 1,NP2
C                  ---   IP EST-IL UN POINT COMMUN ?  ---
                  IF ( NTPOC(IP) .EQ. 0 ) THEN
C                    NON
                     INEW = INEW + 1
                     I42 = ND1 * (IP - 1 ) + 1
                     I43 = ND1 * (INEW - 1 ) + 1
                     DO 27 J=1,ND1
                        DB43(I43+J-1) = DB42(I42+J-1)
   27                CONTINUE
                  END IF
   28          CONTINUE
            END IF
            LTDLS = MULT * NTDLS
            IF ( NTYP .EQ. 2 ) THEN
               WRITE (NFBS) LTDLS,(B43(J),J=1,LTDLS)
            ELSE
               WRITE (NFBS) LTDLS,(DB43(J),J=1,LTDLS/2)
            END IF
   29    CONTINUE
      END IF
      END
