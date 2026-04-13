      SUBROUTINE TAM(M,NFAMAT,NIAMAT,NFMUA,NIMUA)
C .....................................................................
C BUT :  TRANSFORMER UNE S.D. AMAT EN MEMOIRE CENTRALE EN UNE S.D MUA
C ---    EN UNE S.D. MUA EN MEMOIRE CENTRALE
C .....................................................................
C  PARAMETRES D'ENTREE :
C  -------------------
C  M      : SUPER TABLEAU DE TRAVAIL
C  NFAMAT : NUMERO DE FICHIER DE LA S.D.E. AMAT
C  NIAMAT : NUMERO DE NIVEAU DE LA S.D.E. AMAT
C  NTMUA  : NOMBRE DE TABLEAUX A ASSOCIER A LA SD MUA
C  PARAMETRES DE SORTIE :
C  ---------------------
C  NFMUA  : NUMERO DE FICHIER DE LA S.D.E. MUA
C  NIMUA  : NUMERO DE NIVEAU DE LA S.D.E. MUA
C .....................................................................
C PROGRAMMEUR  : MARINA VIDRASCU  INRIA  JANVIER 1987
C                PASCAL JOLY      UPMC   MARS    1989
C .....................................................................
      CHARACTER*4 CHAR4
      CHARACTER*80 KINFO
      DIMENSION M(*),NZMUA(19),NZAMAT(22)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      COMMON /ALAMAT/NEAMAT,NAMA0,IAAMA0,LAMA0,NAMA1,IAAMA1,LAMA1,
     +                      NAMA2,IAAMA2,LAMA2,NAMA3,IAAMA3,LAMA3,
     +                      NAMA4,IAAMA4,LAMA4,NAMA5,IAAMA5,LAMA5,
     +                      NAMA6,IAAMA6,LAMA6
      EQUIVALENCE (NEMUA,NZMUA(1)),(NEAMAT,NZAMAT(1))
  100 FORMAT(1X,78('&')/' MODULE TAM : ',20A4/1X,78('&')/)
  110 FORMAT(' S.D.E. AMAT          (NFAMAT ET NIAMAT) : ',2I6,/,
     +       ' S.D.S. MUA           (NFMUA  ET NIMUA ) : ',2I6)
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KINFO('TITRE')
      IF ( IMPRE .GT. 2 ) WRITE(IMPRIM,110) NFAMAT,NIAMAT,NFMUA,NIMUA
C
C    ADRESSAGE DE LA S.D. AMAT
C    -------------------------
      CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,NZAMAT,22,NCAMAT,ICAMAT)
      IF (NFAMAT .GT. 0) READ(NFAMAT) LE,(M(IAAMA6+I-1),I = 1,LE)
      NTDL   = M(IAAMA2)
      NTY    = M(IAAMA2+1)
      NCODST = M(IAAMA2+5)
      ND     = M(IAAMA2+6)
      NOE    = M(IAAMA2+7)
C
C    ADRESSAGE DE LA S.D.S MUA
C    -------------------------
      CALL INICSD(M,'MUA ',NIMUA,NZMUA,19,NCMUA,ICMUA)
      CALL TYPMOT(NTY,NBREMO)
      LMUA0 = MAX(LMUA0,32)
      CALL READRE(1,CHAR4(NMUA0),IAMUA0,LMUA0,M,NRET)
C
C    INITIALISATION DU 1-ER TABLEAU DE LA S.D MUA
C    --------------------------------------------
      NTMUA = M (IAAMA0+31)
      CALL INTAB0('MUA ',NIMUA,NTMUA,M(IAMUA0))
      IF ( NTMUA .GT. 0 ) THEN
         LMUA1     = 22 * NTMUA
         CALL READRE(1,CHAR4(NMUA1),IAMUA1,LMUA1,M,NRET)
         CALL TRTATA(M(IAAMA1),M(IAMUA1),LMUA1)
      END IF
C
C    LE TABLEAU MUA2
C    ---------------
      LMUA2 = MAX(LMUA2,12)
      CALL READRE(1,CHAR4(NMUA2),IAMUA2,LMUA2,M,NRET)
      M(IAMUA2)      = NTY
      M(IAMUA2 + 1 ) = 1
      M(IAMUA2 + 2 ) = NTDL
      M(IAMUA2 + 4 ) = 1
      M(IAMUA2 + 5 ) = NCODST
      M(IAMUA2 + 8 ) = ND
      M(IAMUA2 + 9 ) = NOE
      M(IAMUA2 + 10) = NTDL
      M(IAMUA2 + 11) = 1
C
C     TABLEAU MUA3
C     ------------
      LMUA3 = 2
      CALL READRE(1,CHAR4(NMUA3),IAMUA3,LMUA3,M,NRET)
      M(IAMUA3) = 0
      M(IAMUA3+1) = NTDL
C
C     TABLEAU MUA4
C     ------------
      LMUA4  = MAX(LMUA4,NTDL+1)
      CALL READRE(1,CHAR4(NMUA4),IAMUA4,LMUA4,M,NRET)
      LBDPDL = 0
      M(IAMUA4) = 0
      IF (NCODST.EQ.1) THEN
          MULT = 1
      ELSE IF (NCODST.EQ.-1) THEN
          MULT = 2
      END IF
      DO 1 I = 1,NTDL
         IAK  = M(IAAMA4+I-1)
         J    = M(IAAMA5+IAK)
         LL   = MAX(I-J,0)
         LBDPDL = MAX(LBDPDL,LL+1)
         M(IAMUA4+I) = M(IAMUA4+I-1) + LL * MULT + 1
    1 CONTINUE
      IF (ND .NE. 0) THEN
         LBDP = (LBDPDL - 1)/ND + 1
      ELSE
         LBDP = LBDPDL
      END IF
      M(IAMUA2 + 6 ) = LBDP
      M(IAMUA2 + 7 ) = LBDPDL
C
C     ADRESSAGE DU TABLEAU MUA5
C     -------------------------
      LMUA5 =  M(IAMUA4+NTDL) * NBREMO
      CALL READRE(NTY,CHAR4(NMUA5),IAMUA5,LMUA5,M,NRET)
C
C     CONSTRUCTION DE LA MATRICE
C     --------------------------
      IF (NCODST.EQ.1) THEN
         CALL CMUA5S(NTDL,M(IAAMA4),M(IAAMA5),M(IAAMA6),
     +                    M(IAMUA4),M(IAMUA5))
      ELSE IF (NCODST.EQ.-1) THEN
         CALL CMUA5N(NTDL,M(IAAMA4),M(IAAMA5),M(IAAMA6),
     +                    M(IAMUA4),M(IAMUA5))
      END IF
C
C     SAUVEGARDE DE LA S.D. MUA ( SANS LA MATRICE )
C     ---------------------------------------------
      CALL SDSAUV(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA,I)
      IF (NFMUA.GT.0) THEN
         WRITE(NFMUA) LMUA5,(M(IAMUA5+I-1),I=1,LMUA5)
      END IF
      CLOSE(NFMUA)
      CLOSE(NFAMAT)
      RETURN
      END

