      SUBROUTINE PRMUAM(M,NFSDE,NISDE,ITYPE,NORMIN,NTDL,NTCOEF,IATAB,
     +                  NOMTAB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESSINER ( PAR UN SYMBOLE ) LES SEULS ELEMENTS NON NULS D'UNE
C  ---   MATRICE ' AMAT '  : FICHIER NFAMAT , NIVEAU NIAMAT
C        IDEM POUR UNE ' MUA  '
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN : M,NF(NI)SDE : LE SUPER TABLEAU , LA S.D. E DE TYPE ITYPE
C  --
C  OUT : NORMIN,NTDL,NTCOEF,IATAB
C  ---
C  NORMIN : LARGEUR DE BANDE
C  NTDL   : MNEMO MODULEF USUEL
C  NTCOEF : NOMBRE DE LIGNES ( ET DE COLONNES )
C  IATAB  : ADRESSE DES ELEMENTS ( X  Y ) EN ENTIER
C  NOMTAB : NOM DE CE TABLEAU
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE  INRIA 1984
C  ...................................................................
      CHARACTER*4 CHAR4,NOMTAB
      DIMENSION M(*),NZAMAT(22),NZMUA(19)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALAMAT/NEAMAT,NAMAT0,IAMAT0,LMAT0,NAMAT1,IAMAT1,LMAT1,
     +                     NAMAT2,IAMAT2,LMAT2,NAMAT3,IAMAT3,LMAT3,
     +                     NAMAT4,IAMAT4,LMAT4,NAMAT5,IAMAT5,LMAT5,
     +                     NAMAT6,IAMAT6,LMAT6
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      EQUIVALENCE (NEAMAT,NZAMAT(1)),(NEMUA,NZMUA(1))
  100 FORMAT(' %% ERREUR PRMUAM : MODE DE STOCKAGE NON PREVU ' )
  200 FORMAT(20I6)
      IF ( ITYPE .EQ. 1 ) THEN
C
C       RESTAURATION DE LA S.D.E. AMAT
C       ------------------------------
         CALL SDREST(M,'AMAT',NFSDE,NISDE,NZAMAT,22,NCAMAT,ICAMAT)
         NMASMS = M(IAMAT2 + 8 )
         IF ( NMASMS .NE. 0 ) CALL TUER(CHAR4(NAMAT6),M)
C
         NTDL   = M(IAMAT2)
         NTCOEF = M(IAMAT2 + 2 )
         NORMIN = 0
         DO 1 J=1,LMAT4
            NDIF = J - M( IAMAT5 + M(IAMAT4+J-1) - 1 ) + 1
            NORMIN = MAX(NORMIN,NDIF)
    1    CONTINUE
         IATAB4 = IAMAT4
         IATAB5 = IAMAT5
      ELSE IF ( ITYPE .EQ. 0 ) THEN
C
C        RESTAURATION DE LA S.D.E. MUA
C        -----------------------------
         CALL SDREST(M,'MUA ',NFSDE,NISDE,NZMUA,19,NCMUA,ICMUA)
         CALL TUER(CHAR4(NMUA5),M)
C
         NTDL   = M(IAMUA2 + 10 )
         NORMIN = M(IAMUA2 +  7 )
         NTCOEF = M(IAMUA4 + LMUA4 - 1 )
         IATAB4 = IAMUA4
         IATAB5 = IAMUA4
      ELSE
         WRITE (IMPRIM,100)
         STOP
      END IF
C
      LTAB  = 2 * NTCOEF
      CALL READRE(1,'PRAM',IATAB,LTAB,M,NRET)
C
C   REMPLIR CE TABLEAU : TAB(1,K) = I , TAB(2,K) = J
C   ------------------------------------------------
      CALL CALPRO(NTDL,ITYPE,M(IATAB4),M(IATAB5),M(IATAB))
      NOMTAB = 'PRAM'
      END
