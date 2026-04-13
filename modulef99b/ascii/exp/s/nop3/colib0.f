      SUBROUTINE COLIB0 (M,XM,NFNOPO,NINOPO)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : MAILLAGE 2-D ET 3-D PAR APPEL DE COLIB2  ( DONNEES PAR CARTES )
C ---
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C ---------------------
C M      : LE SUPER-TABLEAU
C NF(NI)NOPO : NUMERO DU FICHIER NOPO DE SORTIE  ET NIVEAU DE LA S.D.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  F.PISTRE  PL.G. INRIA  MARS 82  DEC 88
C ....................................................................
      DIMENSION M(*),XM(*)
      INTEGER LS(8)
 1000 FORMAT(/,' %% ERREUR COLIB0 : NUMERO DE SOMMET SUPERIEUR AU '
     +       ,'NOMBRE DE SOMMETS !')
 1001 FORMAT(/,' %% ERREUR COLIB0 : NUMERO D''ARETE SUPERIEUR AU',
     +         ' NOMBRE D''ARETES !')
 1002 FORMAT(/,' %% ERREUR COLIB0 : NUMERO D''ELEMENT GROSSIER ',
     +         'SUPERIEUR AU NOMBRE D''ELEMENTS GROSSIERS !')
C
C    LECTURE DES GENERALITES DU MAILLAGE
C    -----------------------------------
      IMPRIM = IINFO('IMPRIMANTE')
      CALL LIBENT(NBS)
      CALL LIBENT(NA)
      CALL LIBENT(NBSUP)
      CALL LIBENT(IMPRE)
      CALL BAVARD(IMPRE)
      CALL LIBENT(NBFI)
      CALL LIBENT(NDIMS)
C
C    ADRESSAGE DES TABLEAUX
C    ----------------------
C    ADRESSAGE DU TABLEAU DES COORDONNEES
C    ------------------------------------
      LXYZ   = 3 * NBS
      CALL READRE(2,':XYZ',IAXYZ,LXYZ,M,NRET)
C
C    ADRESSAGE DU TABLEAU DES NUMEROS DE REFERENCE
C    DES SOMMETS
C    -----------
      LICD   = NBS
      CALL READRE(1,':ICD',IAICD,LICD,M,NRET)
C
C    ADRESSAGE DU TABLEAU DES ARETES
C    -------------------------------
      LNAR   = 5 * NA
      CALL READRE(1,':NAR',IANAR,LNAR,M,NRET)
C
C    ADRESSAGE DU TABLEAU DES FACES REFERENCEES
C    ------------------------------------------
      IF ( NBFI .GT. 0 ) THEN
         LNFR   = 6 * NBFI
         CALL READRE(1,':NFR',IANFR,LNFR,M,NRET)
      ELSE
         IANFR = 1
      END IF
C
C    ADRESSAGE DU TABLEAU DES ELEMENTS GROSSIERS
C    -------------------------------------------
      LNSU   = 11 * NBSUP
      CALL READRE(1,':NSU',IANSU,LNSU,M,NRET)
C
C    ADRESSAGE DES TABLEAUX DE COORDONNEES INTERMEDIAIRES
C    ----------------------------------------------------
      CALL MAXTAM(M,IAXIM,LXIM)
      LXIM   = LXIM / 3 - 10
      CALL READRE(2,':XIM',IAXIM,LXIM,M,NRET)
      CALL MAXTAM(M,IAXIN,LXIN)
      LXIN   = LXIN / 2 - 10
      CALL READRE(2,':XIN',IAXIN,LXIN,M,NRET)
      CALL MAXTAM(M,IAIND,LIND)
      LIND = LIND - 10
      CALL READRE(1,':IND',IAIND,LIND,M,NRET)
C
C    LECTURE DES COORDONNEES
C    -----------------------
      DO 2 I=1,NBS
         CALL LIBENT(K)
         CALL LIBENT(NR)
         CALL LIBRSP(X)
         CALL LIBRSP(Y)
         CALL LIBRSP(Z)
         IF ( K .GT. NBS ) GO TO 101
         KK = IAXYZ + 3*(K - 1)
         XM(KK    ) = X
         XM(KK + 1) = Y
         XM(KK + 2) = Z
         M(IAICD + K - 1) = NR
    2 CONTINUE
C
C    LECTURE DES ARETES
C    ------------------
      IND1 = IAXIM
      NJC  = 0
      NAC  = 0
      DO 4 I=1,NA
         CALL LIBENT(K)
         CALL LIBENT(JA)
         CALL LIBENT(JB)
         CALL LIBENT(JC)
         CALL LIBENT(JD)
         CALL LIBENT(JFI)
         IF (K .GT. NA) GO TO 102
         KK = IANAR + 5*(K-1)
         M(KK    ) = JA
         M(KK + 1) = JB
         M(KK + 2) = JC
         M(KK + 3) = JD
         M(KK + 4) = JFI
         IF (JC .NE. 1) GO TO 4
         NJC  = NJC + 1
         DO 3 J=1,JD
            CALL LIBRSP(X)
            CALL LIBRSP(Y)
            CALL LIBRSP(Z)
            XM(IND1 + 3*(J-1)    ) = X
            XM(IND1 + 3*(J-1) + 1) = Y
            XM(IND1 + 3*(J-1) + 2) = Z
            NAC = NAC + 1
    3    CONTINUE
         M(IAIND + 3*(NJC-1))     = K
         M(IAIND + 3*(NJC-1) + 1) = IND1 - IAXIM + 1
         M(IAIND + 3*(NJC-1) + 2) = 3 * JD
         IND1 = IND1 + 3*JD
    4 CONTINUE
      IF (NAC .EQ. 0) GO TO 41
      CALL TRIXYZ(XM(IAXIM),XM(IAXIN),M(IAIND),NJC)
      CALL TUER(':XIM',M)
      CALL TUER(':IND',M)
      L = 3 * NAC
      IAXIN = 0
      CALL READRE(2,':XIN',IAXIN,L,M,NRET)
      GO TO 42
   41 CONTINUE
      CALL TUER(':XIM',M)
      CALL TUER(':XIN',M)
      CALL TUER(':IND',M)
   42 CONTINUE
C
C    LECTURE DES FACES REFERENCEES
C    -----------------------------
      IF ( NBFI .GT. 0 ) THEN
         DO 7 I=1,NBFI
            CALL LIBENT(ICODE)
            CALL LIBENT(K)
            LS(4) = 0
            DO 5 J=1,K
               CALL LIBENT(LS(J))
    5       CONTINUE
            II = IANFR + 6*(I - 1)
            M(II    ) = ICODE
            M(II + 1) = K
            DO 6 J=1,4
               M(II + 1 + J) = LS(J)
    6       CONTINUE
    7    CONTINUE
      END IF
C
C    LECTURE DES ELEMENTS GROSSIERS
C    ------------------------------
      DO 14 N=1,NBSUP
         CALL LIBENT(K)
         CALL LIBENT(IT)
         IF (K .GT. NBSUP) GO TO 103
         IT1 = NBSOME(IT)
         DO 8 I=1,8
            LS(I) = 0
    8    CONTINUE
         DO 9 I=1,IT1
            CALL LIBENT(LS(I))
    9    CONTINUE
         CALL LIBENT(NDEC)
C        !!!!!!!!!
         NDEC = IT
C        !!!!!!!!!
         CALL LIBENT(IZONE)
         KK = IANSU + 11*(K - 1)
         M(KK    ) = IT
         DO 13 I=1,8
            M(KK + I ) = LS(I)
   13    CONTINUE
         M(KK + 9 ) = NDEC
         M(KK + 10) = IZONE
   14 CONTINUE
C
C    APPEL DE COLIB2
C    ---------------
      CALL COLIB2(M,NFNOPO,NINOPO,NDIMS,NBS,NA,NBSUP,NBFI,
     +            M(IAXYZ),M(IAICD),M(IANAR),M(IAXIN),
     +            M(IANFR),M(IANSU))
      CALL TUER(':XYZ',M)
      CALL TUER(':ICD',M)
      CALL TUER(':NAR',M)
      CALL TUER(':NSU',M)
      IF (NBFI .EQ. 0) GO TO 15
         CALL TUER(':NFR',M)
   15 CONTINUE
      IF (NJC .EQ. 0) GO TO 16
         CALL TUER(':XIN',M)
   16 CONTINUE
      RETURN
  101 WRITE(IMPRIM,1000)
      STOP
  102 WRITE(IMPRIM,1001)
      STOP
  103 WRITE(IMPRIM,1002)
      STOP
      END
