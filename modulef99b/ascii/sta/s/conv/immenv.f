      SUBROUTINE IMMENV(IMPR)
C      SUBROUTINE IMMENU(IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE :  PROVIDES THE MENU AVAILABLE IN CNVAPN ( DATA GENERATOR
C  -------    FOR 2D MESH )          ( PREPROCESSOR APNOXX )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P-L GEORGE
C  ...................................................................
      PARAMETER (LMOTCL=33)
      CHARACTER*4 MOTCLE(LMOTCL),IN
      LOGICAL ITEST,ISORT,IMPR
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA MOTCLE/'COUR','POIN','LIGN','QUAC','TRIA','TRIH','MANU',
     +            'BARR','OBJE','TRAN','ROTA','SYMD','DILA','RECO',
     +            'Q4T ','RETR','AFFL','REGU','ADPO','RENC','RENE',
     +            'NUME','SAUV','FIN ','LIRE','CONT','INTR','TUER',
     +            'IMPR','MENU','DESS','EXTR','?   '/
  100 FORMAT(' *****  LIST OF THE ',I6,' KEY-WORDS  ***** ')
  200 FORMAT(/,4X,10(A4,4X))
  110 FORMAT(/,' **  PREPARATION  STEP **')
  210 FORMAT(/' -- ',A4,'  : GENERATES CARACTERISTICAL CURVES'/
     +       ' -- ',A4,'  : GENERATES CARACTERISTICAL POINTS'/
     +       ' -- ',A4,'  : GENERATES CARACTERISTICAL LINES')
  120 FORMAT(/,' **  MESHING STEP  **')
  220 FORMAT(/,' -- ',A4,'  : MESHES ANY ''QUADRANGLE'''/
     +       ' -- ',A4,'  : MESHES ANY DOMAIN  ( 1 )'/
     +       ' -- ',A4,'  : MESHES ANY DOMAIN ( 2 )'/
     +       ' -- ',A4,'  : MESHES FROM MANUAL DATAS'/
     +       ' -- ',A4,'  : MESHES IN SEGMENTS'/
     +       ' -- ',A4,'  : MESHES ONE CATALOGUED OBJET ')
  130 FORMAT(/,' **  MODIFYING STEP  **')
  230 FORMAT(/,' -- ',A4,'  : TRANSLATES ANY MESH'/
     +       ' -- ',A4,'  : ROTATES ANY MESH'/
     +       ' -- ',A4,'  : SYMMETRIES ANY MESH'/
     +       ' -- ',A4,'  : DILATES ANY MESH'/
     +       ' -- ',A4,'  : PASTES TOGETHER TWO MESHES'/
     +       ' -- ',A4,'  : CUTS EACH QUADRANGLE INTO 4 TRIANGLES'/
     +       ' -- ',A4,'  : CUTS EACH ELEMENT IN N**2 ELEMENTS'/
     +       ' -- ',A4,'  : REFINES LOCALLY ANY MESH'/
     +       ' -- ',A4,'  : REGULARISES ANY MESH')
  140 FORMAT(/,' **  INTERPOLATING STEP  **')
  240 FORMAT(/,' -- ',A4,'  : GENERATES NODES DIFFERENT FROM VERTICES')
  150 FORMAT(/,' **  RENUMBERING STEP  **')
  250 FORMAT(/,' -- ',A4,'  : RENUMBERS THE NODES'/
     +       ' -- ',A4,'  : AND  ELEMENTS')
  160 FORMAT(/,' **  FACILITIES  **')
  260 FORMAT(/,' -- ',A4,'  : MODIFIES  REFERENCE NUMBERS OR '
     +        ,'SUB-DOMAIN NUMBERS'/
     +       ' -- ',A4,'  : SAVES ON A SEQUENTIAL ACCES FILE'/
     +       ' -- ',A4,'  : END OF JOB'/
     +       ' -- ',A4,'  : READS DATAS ON ANOTHER FILE'/
     +       ' -- ',A4,'  : CHECKS COMPATIBILLITY OF DATAS ( OR NOT )'/
     +       ' -- ',A4,'  : INTRODUCES IN CORE A DATA-STRUCTURE NOPO ',
     +                     'FROM ITS FILE'/
     +      ,' -- ',A4,'  : CANCELLES A DATA-STRUCTURE NOPO FROM THE ',
     +                     'SUPER ARRAY'/
     +       ' -- ',A4,'  : PRINTS A DATA-STRUCTURE ( LYING IN CORE) '/
     +       ' -- ',A4,'  : LIST THIS MENU'/
     +       ' -- ',A4,'  : DRAW THE MESH'/
     +       ' -- ',A4,'  : EXTRACTION OF REFERENCES '/
     +       ' -- ',A4,'  : LIST THE MENU')
  300 FORMAT(//,' -- MORE  (YES-NO) ?')
  400 FORMAT(/' *****  RETURN TO THE PREPROCESSOR  ***** '/)
      WRITE(IMPRIM,100) LMOTCL
      IF ( IMPR ) WRITE(IMPRIM,110)
      WRITE(IMPRIM,200) (MOTCLE(J),J=1,3)
      IF ( IMPR ) WRITE(IMPRIM,210) (MOTCLE(J),J=1,3)
      IF ( IMPR ) WRITE(IMPRIM,120)
      WRITE(IMPRIM,200) (MOTCLE(J),J=4,9)
      IF ( IMPR ) WRITE(IMPRIM,220) (MOTCLE(J),J=4,9)
      IF ( .NOT. IMPR ) GO TO 2
    1 CONTINUE
      WRITE(IMPRIM,300)
      CALL LIBMAJ(IN)
      CALL REPONS(IN,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( .NOT. ITEST ) GO TO 5
    2 CONTINUE
      IF ( IMPR ) WRITE(IMPRIM,130)
      WRITE(IMPRIM,200) (MOTCLE(J),J=10,18)
      IF ( IMPR ) WRITE(IMPRIM,230) (MOTCLE(J),J=10,18)
      IF ( IMPR ) WRITE(IMPRIM,140)
      WRITE(IMPRIM,200) MOTCLE(19)
      IF ( IMPR ) WRITE(IMPRIM,240) MOTCLE(19)
      IF ( .NOT. IMPR ) GO TO 4
    3 CONTINUE
      WRITE(IMPRIM,300)
      CALL LIBMAJ(IN)
      CALL REPONS(IN,ITEST,ISORT)
      IF ( ISORT ) GO TO 3
      IF ( .NOT. ITEST )GO TO 5
    4 CONTINUE
      IF ( IMPR ) WRITE(IMPRIM,150)
      WRITE(IMPRIM,200) (MOTCLE(J),J=20,21)
      IF ( IMPR ) WRITE(IMPRIM,250) (MOTCLE(J),J=20,21)
      IF ( IMPR ) WRITE(IMPRIM,160)
      WRITE(IMPRIM,200) (MOTCLE(J),J=22,32)
      IF ( IMPR ) WRITE(IMPRIM,260) (MOTCLE(J),J=22,33)
    5 WRITE(IMPRIM,400)
      END
