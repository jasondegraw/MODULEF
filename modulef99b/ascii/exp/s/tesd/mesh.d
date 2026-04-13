$------------------------------------------------------------
$ DATA CARD FOR INITI: TITLE
$------------------------------------------------------------
'EXAMPLE, STEP 1: PROGRAM MESH'
$------------------------------------------------------------
$ DATA CARDS FOR APNOPO
$------------------------------------------------------------
$  [REMARK:  FOR THE UNIT SQUARE IT IS SIMPLER TO TRIANGULATE
$  USING THE KEYWORD OBJE, BUT IN THE INTEREST OF GENERALITY
$  WE USE DEFINE THE DOMAIN VIA POINTS AND LINES AND USE TRIA.]
$  ENTER POINTS
'POIN'
$  PRINTING   # OF POINTS
$  IMPRE        NPOINT
    2             4
$  FOR EACH POINT, GIVE
$  # OF PT.  REF #     X     Y
$  NOP(I)  NREF(I)    X(I)  Y(I)
    1        1         0.    0.
    2        1         1.    0.
    3        1         1.    1.
    4        1         0.    1.
$  ENTER LINES
'LIGN'
$  PRINTING   # OF LINES
    2            4
$  FOR EACH LINE, GIVE
$     LINE #  # NODES   #END 1   #END 2   REF. # LINE OPT.  RATIO
$      NOLIG   NOELIG   NEXTR1   NEXTR2   NOREFL  NFFRON   RAISON
         1        3        1        2        1       0       1.0
         2        3        2        3        2       0       1.0
         3        3        3        4        1       0       1.0
         4        3        4        1        1       0       1.0
$   TRIANGULATE
'TRIA'
$ PRINTING   LEVEL   SUBDOMAIN#   # OF LINES  SENSE
$ IMPRE     NIVEAU     NUDSD        NBRELI     NS1L
    2          1         1            4         1
$ LINES DESCRIBING (SUB)DOMAIN, IN ORDER
    1     2     3   4
$ RENUMBER THE NODES AND ELEMENTS TO DECREASE MATRIX BAND WIDTH
'RENE'
$ PRINTING   LEVEL IN   LEVEL OUT
$ IMPRE        NIVO1      NIVO2
    2            1          2
$ DONE
'FIN'
