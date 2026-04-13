      SUBROUTINE SYMBNW(M,DM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C APPEL DE MODNOP ET / OU SYMBEL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,IMPRES(11,2)*37,TYPESD*4
      DIMENSION NNF(100),NNDSD(10),ITYPE(1),TRANS(12),M(*)
      DOUBLE PRECISION DM
  100 FORMAT(/' *** ',A37,A20,' *** '/)
  200 FORMAT(' -- ',A37,' ? ')
  250 FORMAT(' ** ',A37)
  300 FORMAT(A37,A37)
C
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      IMPRES(1,1) = ' APPEL DE SYMNOP OU DE SYMBEL     : '
      IMPRES(1,2) = ' SYMNOP OR SYMBEL RUNNING         : '
      IMPRES(2,1) = ' ( SYMETRIES )                      '
      IMPRES(2,2) = ' ( SYMMETRIES )                     '
      WRITE (IMPRIM,100) IMPRES(1,ILANG+1),IMPRES(2,ILANG+1)
C     ------   AFFECTATIONS DES FICHIERS   ------
      IMPRES(1,1) = ' TRAITEMENT DE NOPO (0) OU B (1)    '
      IMPRES(1,2) = ' DEALING WITH NOPO (0) OR B (1)     '
      WRITE (IMPRIM,200) IMPRES(1,ILANG+1)
      CALL LIBENT(NOPT)
C     ---   DONNEES COMMUNES   ---
      IMPRES(1,1) = ' SYMETRIE / DROITE (2) OU / PLAN (3) '
      IMPRES(1,2) = ' SYMMETRY / LINE (2) OR / PLANE (3)  '
    1 WRITE (IMPRIM,200) IMPRES(1,ILANG+1)
      CALL LIBENT(NDIM)
      IF ( NDIM .EQ. 3 ) THEN
         IMPRES(1,1) = ' EQUATION AX+BY+CZ+D=0.   : A B C D '
         WRITE (IMPRIM,200) IMPRES(1,1)
         CALL LECTU4(2,AA,BB,CC,DD)
      ELSE IF ( NDIM .EQ. 2 ) THEN
         IMPRES(1,1) = ' EQUATION AX+BY+C=0.      : A B C   '
         WRITE (IMPRIM,200) IMPRES(1,1)
         CALL LECTU3(2,AA,BB,CC)
      ELSE
         GO TO 1
      END IF
      IMPRES(1,1) = ' PARAMETRE D''IMPRESSION              '
      IMPRES(1,2) = ' PRINTOUTS''RATE                      '
      WRITE (IMPRIM,200) IMPRES(1,ILANG+1)
      CALL LIBENT(IMPRE)
      CALL BAVARD(IMPRE)
C
      IF ( NOPT .EQ. 1) GO TO 7
         IMPRES(1,1) = ' NOM DU FICHIER DE LA S.D.E. NOPO   '
         IMPRES(1,2) = ' NAME OF THE FILE OF THE I.D.S. NOPO'
   20    WRITE (IMPRIM,200) IMPRES(1,ILANG+1)
         CALL LIBCAR(NOMFIC)
         NFNOPE = 10
         CALL TRUNIT (NFNOPE)
         CALL OUVRIR(NFNOPE,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 20
         CALL SDLEC2(M,NFNOPE,'XTAB',IAT,LTAB,TYPESD,NTAB,NINOPE)
         IMPRES(1,1) = ' NOM DU FICHIER DE LA S.D.S. NOPO   '
         IMPRES(1,2) = ' NAME OF THE FILE OF THE O.D.S. NOPO'
         WRITE (IMPRES(2,1),'(A26,I6,A3)') '+ NIVEAU ( DIFFERENT DE  :',
     +         NINOPE,' ) '
         WRITE (IMPRES(2,2),'(A26,I6,A3)') '+ LEVEL ( DIFFERENT FROM :',
     +         NINOPE,' ) '
         REWIND NFNOPE
         WRITE (IMPRIM,300) IMPRES(1,ILANG+1),IMPRES(2,ILANG+1)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINOPS)
         NFNOPS = 11
         CALL TRUNIT (NFNOPS)
         CALL OUVRIS(NFNOPS,NOMFIC,'UNFORMATTED',0)
C        ------   DONNEES PROPRES   ------
         IMPRES(1,1) = ' NOMBRE DE REFERENCES A CHANGER     '
         IMPRES(1,2) = ' NUMBER OF REFERENCES TO MODIFY     '
         IMPRES(2,1) = ' DONNER ANCIEN ET NOUVEAU NUMERO    '
         IMPRES(2,2) = ' TYPE OLD AND NEW NUMBER            '
         WRITE (IMPRIM,200) IMPRES(1,ILANG+1)
         CALL LIBENT(LREF)
         IF ( LREF .NE. 0 ) THEN
            DO 3 J=1,LREF
               WRITE (IMPRIM,200) IMPRES(2,ILANG+1)
               CALL LECTU2(1,NNF(2*J-1),NNF(2*J))
               WRITE (IMPRES(3,1) ,'(A14,I6,A10,I6)' ) ' LA REFERENCE ',
     +         NNF(2*J-1),'  DEVIENT ',NNF(2*J)
               WRITE (IMPRES(3,2) ,'(A14,I6,A10,I6)' ) '    REFERENCE ',
     +         NNF(2*J-1),'  BECOMES ',NNF(2*J)
               WRITE (IMPRIM,250) IMPRES(3,ILANG+1)
    3       CONTINUE
         END IF
         IMPRES(1,1) = ' NOMBRE DE SOUS-DOMAINES A CHANGER  '
         IMPRES(1,2) = ' NUMBER OF SUB-DOMAINS TO MODIFY    '
         WRITE (IMPRIM,200) IMPRES(1,ILANG+1)
         CALL LIBENT(LSD)
         IF ( LSD .NE.0 ) THEN
            DO 5 J=1,LSD
               WRITE (IMPRIM,200) IMPRES(2,ILANG+1)
               CALL LECTU2(1,NNDSD(2*J-1),NNDSD(2*J))
               WRITE (IMPRES(3,1) ,'(A14,I6,A10,I6)' ) ' LE DOMAINE   ',
     +         NNDSD(2*J-1),'  DEVIENT ',NNDSD(2*J)
               WRITE (IMPRES(3,2) ,'(A14,I6,A10,I6)' ) '    DOMAIN    ',
     +         NNDSD(2*J-1),'  BECOMES ',NNDSD(2*J)
               WRITE (IMPRIM,250) IMPRES(3,ILANG+1)
    5       CONTINUE
         END IF
C
C        APPEL DE MODNOP
C
         NTRANS = 1
         ITYPE(NTRANS) = 2
         TRANS(1) = AA
         TRANS(2) = BB
         TRANS(3) = CC
         IF ( NDIM .EQ. 3 ) TRANS(4) = DD
         INVER = 1
         CALL MODNOP(M,NFNOPE,NINOPE,NFNOPS,NINOPS,NTRANS,ITYPE,TRANS,
     +               INVER,LREF,NNF,LSD,NNDSD)
         CLOSE (NFNOPE)
         CLOSE (NFNOPS)
         RETURN
    7 CONTINUE
C     ------   AFFECTATION DES FICHIERS   ------
         IMPRES(1,1) = ' NOM DU FICHIER DE LA S.D.E. B      '
         IMPRES(1,2) = ' NAME OF THE FILE OF THE I.D.S. B   '
   21    WRITE (IMPRIM,200) IMPRES(1,ILANG+1)
         CALL LIBCAR(NOMFIC)
         NFBE = 26
         CALL TRUNIT (NFBE)
         CALL OUVRIR(NFBE,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 21
         CALL SDLEC2(M,NFBE,':XTB',IATAB2,LONG2,TYPESD,NBTA1,NIBE)
         CALL TUER(':XTB',M)
         IMPRES(1,1) = ' NOM DU FICHIER DE LA S.D.S. B      '
         IMPRES(1,2) = ' NAME OF THE FILE OF THE O.D.S. B   '
         WRITE (IMPRES(2,1),'(A26,I6,A3)') '+ NIVEAU ( DIFFERENT DE : ',
     +         NIBE,' ) '
         WRITE (IMPRES(2,2),'(A26,I6,A3)') '+ LEVEL ( DIFFERENT FROM :',
     +         NIBE,' ) '
         WRITE (IMPRIM,300) IMPRES(1,ILANG+1),IMPRES(2,ILANG+1)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBS)
         NFBS = 27
         CALL TRUNIT (NFBS)
         CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
C
         CALL SYMBEL(M,M,NFBE,NIBE,NFBS,NIBS,NDIM,AA,BB,CC,DD)
         CLOSE (NFBE)
         CLOSE (NFBS)
      END
