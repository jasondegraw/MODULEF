      SUBROUTINE EVPROF(M,NCODA,NCODB,NTDL,IAMUA,IAMUB,IAMA,IAMB,IRET,
     +                  NZMUA)
C  .................................................................
C   SUBROUTINE EVPROF
C  .................................................................
C   BUT :  COMPARAISON DES PROFILS DE LA MATRICE A (NCODA,IAMUA,IAMA)
C   ---    ET DE B (NCODB,IAMUB,IAMB) ,B NON DIAGONALE,CREATION DU
C          PROFIL MAXIMAL ET RESTRUCTURATION DE B SELON CE NOUVEAU
C          PROFIL.
C          A : ALIAS MASSE , B : ALIAS RIGIDITE
C   OUT : IRET : 0 A EST DIAGONALE
C   ---          1 A ET B ONT MEME PROFIL , SINON IRET = 2
C  .................................................................
C   P.L. GEORGE .  INRIA   MAI 1982
C   MODIFICATION : AOUT 90
C  .................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZMUA(3,0:5)
C
      IAMUA2 = NZMUA(2,2)
      NTY    = M(IAMUA2)
      CALL TYPMOT(NTY,NBREMO)
      LBDPDL = M(IAMUA2+7)
      IRET   = 0
      IF (NCODA.EQ.0) RETURN
      IF (NCODB.LE.0) THEN
         NCODB = 1
         M(IAMUA2+5) = NCODB
      ELSE
         DO 1 I=1,NTDL
            IF (M(IAMUB+I).NE.M(IAMUA+I)) GOTO 2
 1       CONTINUE
         IRET = 1
         RETURN
      ENDIF
 2    IRET = 2
      CALL TUER(CHAR4(NZMUA(1,5)),M)
      NZMUA(2,5)  = 0
      IMUC        = 0
      NTDL1       = NTDL+1
      CALL READRE(1,'MUC ',IMUC,NTDL1,M,LL)
      CALL PROFM1(NTDL,M(IAMUA),M(IAMUB),M(IMUC),LBDPDL)
      NZMUA(3,5) = M(IMUC+NTDL)*NBREMO
      CALL READRE(NTY,CHAR4(NZMUA(1,5)),NZMUA(2,5),NZMUA(3,5),M,NR)
      CALL PROFM2(NTY,NTDL,M(IAMUB),M(IAMB),M(IMUC),M(NZMUA(2,5)))
      NZMUA(2,4) = IMUC
      CALL READRE(1,CHAR4(NZMUA(1,4)),NZMUA(2,4),NTDL1,M,NR)
      M(IAMUA2+3) = NZMUA(3,5)
      M(IAMUA2+7) = LBDPDL
      IAMB        = NZMUA(2,5)
      IAMUB       = NZMUA(2,4)
      END
