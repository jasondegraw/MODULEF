      SUBROUTINE GENE2D(M,NFOUT)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : GENERATION DES DONNEES (HOMOGENEISATION 2D) DE :
C       - APNOPO
C       - COFORC ET COMILI
C       - THELAS
C .....................................................................
      INTEGER M(*)
      CHARACTER*4 OUINON
      LOGICAL ISORT,QUINCO,ALIGNE,UTILIS
      IMPRIM = IINFO('I')
C ---
 1    WRITE(IMPRIM,*)'                                    O     O     O'
      WRITE(IMPRIM,*)'-> FIBRES EN QUINCONCES ? (OUI/NON)    O     O   '
      WRITE(IMPRIM,*)'                                    O     O     O'
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,QUINCO,ISORT)
      IF (ISORT) GO TO 1
      IF (QUINCO)GO TO 4
C ---
 2    WRITE(IMPRIM,*) '                                 O    O    O'
      WRITE(IMPRIM,*) '-> FIBRES ALIGNEES ? (OUI/NON)   O    O    O'
      WRITE(IMPRIM,*) '                                 O    O    O'
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ALIGNE,ISORT)
      IF (ISORT) GO TO 2
      IF (ALIGNE) GO TO 4
C ---
 3    WRITE(IMPRIM,*)'-> FICHIER DATA CREE PAR UTILISATEUR ? (OUI/NON)'
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,UTILIS,ISORT)
      IF (ISORT) GO TO 3
      IF(.NOT. UTILIS) THEN
        WRITE(IMPRIM,*)'*** ON REVIENT AU POINT DE DEPART ***'
        GO TO 1
      END IF
C ---
 4    CONTINUE
      WRITE(IMPRIM,*) '-> CARACTERISTIQUE RESINE : 1 (ISOTROPE      )'
      WRITE(IMPRIM,*) '                            2 (ORTHOTROPE    )'
      WRITE(IMPRIM,*) '                            3 (INCOMPRESSIBLE)'
      CALL LIBENT(IRESIN)
      IF (IRESIN .LT. 1 .OR. IRESIN .GT.3) GO TO 4
 5    WRITE(IMPRIM,*) '-> CARACTERISTIQUE FIBRE  : 1 (ISOTROPE      )'
      WRITE(IMPRIM,*) '                            2 (ORTHOTROPE    )'
      CALL LIBENT(IFIBRE)
      IF (IFIBRE .LT. 1 .OR. IFIBRE .GT.2) GO TO 5
C ---
      IF (QUINCO) THEN
        CALL GENOP9('QUINCONCE',IRESIN,NFOUT)
        NREFIN = 1
      ELSE IF (ALIGNE) THEN
        CALL GENOP9('ALIGNEES ',IRESIN,NFOUT)
        NREFIN = 1
      ELSE IF(UTILIS) THEN
C       CALL GENOP2(NFOUT,IRESIN,NREFIN)
        WRITE (IMPRIM,*) 'GENOP2 : CAS NON IMPLEMENTE'
        GOTO 3
      END IF
C ---
      CALL GETHEL(M,'RESINE',IRESIN,NREFIN,NFOUT)
      CALL GETHEL(M,'FIBRE ',IFIBRE,NREFIN,NFOUT)
      IF(IRESIN .NE. 3)CALL DTHELC(NFOUT)
      IF(IRESIN .EQ. 3)CALL DTHELI(NFOUT)
C ---
      RETURN
      END
