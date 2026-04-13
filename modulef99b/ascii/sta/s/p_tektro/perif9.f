C       PLOTTER TEKTRONIX  EN SORTIE
      SUBROUTINE PERIF9(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
C
      save
c
C   BASE.INS.FTN, /sys/ins, jrw, 07/08/81
C
C   CHANGES:
C     87/02/10  mishkin Added ios_$stdin, etc.
C     86/07/24  geiser IADDR is now an intrinsic.
C     85/03/26  RpS    Added lib_$member_of_set declaration
C     81/09/17  CAS    added declaration of IADDR
C
C   base include file for fortran customers
C---System defined stream id's:
       integer*2
     +     stream_$stdin, stream_$stdout, stream_$errin, stream_$errout
       parameter (
     +     stream_$stdin   = 0,
     +     stream_$stdout  = 1,
     +     stream_$errin   = 2,
     +     stream_$errout  = 3)
       integer*2
     +     ios_$stdin, ios_$stdout, ios_$errin, ios_$errout
       parameter (
     +     ios_$stdin   = 0,
     +     ios_$stdout  = 1,
     +     ios_$errin   = 2,
     +     ios_$errout  = 3)
C---Status "ok" definition:
       integer*4
     +     status_$ok
       parameter (
     +     status_$ok = 0)
C---Functions:
       logical
     +     lib_$member_of_set
C  STREAMS.INS.FTN, /sys/ins, ceb, 02/02/82
%nolist
C  include file for streams clients using Fortran77
C
C      *** FORTRAN CLIENTS' INSERT FILE FOR STREAM USAGE ***
C
      integer*2 stream_$no_stream
      parameter (stream_$no_stream = 16#7fff)
C---   Status code definitions
C - Subsystem & Module codes (high word in status)
      integer*2
     +  stream_$subs,                stream_$m_o,
     +  stream_$m_cr,                stream_$m_gr,
     +  stream_$m_gpr,               stream_$m_sk,
     +  stream_$m_ch,                stream_$m_t,
     +  stream_$m_pr,                stream_$m_repl,
     +  stream_$m_pc,                stream_$m_c,
     +  stream_$m_d,                 stream_$m_i,
     +  stream_$m_redef,             stream_$m_pcr,
     +  stream_$m_smm,               stream_$m_gc,
     +  stream_$m_unk,               stream_$m_ge,
     +  stream_$m_gsfcb,             stream_$m_gpfcb,
     +  stream_$m_fork,              stream_$m_dup,
     +  stream_$m_gbf,               stream_$m_ashk,
     +  stream_$m_fshk,              stream_$m_ishk
      integer*2
     +  stream_$m_byp,               stream_$m_fw,
     +  stream_$m_gXP,               stream_$m_oXP,
     +  stream_$m_pin,               stream_$m_r,
     +  stream_$m_forc,              stream_$m_sw,
     +  stream_$m_dump,              stream_$m_g
C - subsystem code denoting streams
      parameter (
     +  stream_$subs = 16#100)
C - Module codes for status return from streams
      parameter (
     +  stream_$m_o     = 1,
     +  stream_$m_cr    = 2,
     +  stream_$m_gr    = 3,
     +  stream_$m_gpr   = 4,
     +  stream_$m_sk    = 5,
     +  stream_$m_ch    = 6,
     +  stream_$m_t     = 7,
     +  stream_$m_pr    = 8,
     +  stream_$m_repl  = 9,
     +  stream_$m_pc    = 10,
     +  stream_$m_c     = 11,
     +  stream_$m_d     = 12,
     +  stream_$m_i     = 13,
     +  stream_$m_redef = 14,
     +  stream_$m_pcr   = 16,
     +  stream_$m_smm   = 17,
     +  stream_$m_gc    = 18,
     +  stream_$m_unk   = 19,
     +  stream_$m_ge    = 20)
      parameter (
     +  stream_$m_gsfcb = 21,
     +  stream_$m_gpfcb = 22,
     +  stream_$m_fork  = 23,
     +  stream_$m_dup   = 24,
     +  stream_$m_gbf   = 25,
     +  stream_$m_ashk  = 26,
     +  stream_$m_fshk  = 27,
     +  stream_$m_ishk  = 28,
     +  stream_$m_byp   = 29,
     +  stream_$m_fw    = 30,
     +  stream_$m_gXP   = 31,
     +  stream_$m_oXP   = 32,
     +  stream_$m_pin   = 33,
     +  stream_$m_r     = 34,
     +  stream_$m_forc  = 35,
     +  stream_$m_sw    = 36,
     +  stream_$m_dump  = 37,
     +  stream_$m_g     = 38)
C - Error codes (low word in status)
      integer*2
     +  stream_$not_open,               stream_$illegal_operation,
     +  stream_$from_strid_not_open,    stream_$no_avail_target,
     +  stream_$cant_switch,            stream_$illegal_obj_type,
     +  stream_$no_more_streams,        stream_$concurrency_violation,
     +  stream_$end_of_file,            stream_$insuff_memory,
     +  stream_$perm_file_needs_name,   stream_$put_bad_rec_len,
     +  stream_$internal_fatal_err,     stream_$already_exists,
     +  stream_$illegal_w_var_lgth_recs,stream_$bad_pos_on_rec_seek
      integer*2
     +  stream_$BOF_err,                stream_$bad_char_seek,
     +  stream_$bad_open_XP,            stream_$bad_count_field_in_file,
     +  stream_$name_not_found,         stream_$bad_file_hdr,
     +  stream_$bad_location,           stream_$inquire_type_err,
     +  stream_$name_confusion,         stream_$id_oor,
     +  stream_$object_not_found,       stream_$illegal_pad_close,
     +  stream_$illegal_name_redefine,  stream_$obj_deleted,
     +  stream_$name_reqd,              stream_$EOF_pad_put_err
      integer*2
     +  stream_$bad_related_pad,        stream_$resource_lock_err,
     +  stream_$illegal_pad_create_type,stream_$internal_mm_err,
     +  stream_$read_only_err,          stream_$replace_lgth_err,
     +  stream_$redefine_pad_err,       stream_$something_failed,
     +  stream_$file_trouble_warning,   stream_$inquire_warning,
     +  stream_$close_anomaly,          stream_$part_rec_warn,
     +  stream_$device_must_be_local,   stream_$cant_delete_old_name,
     +  stream_$no_rights,              stream_$insufficient_rights
      integer*2
     +  stream_$invalid_data,           stream_$no_table_space,
     +  stream_$need_move_mode,         stream_$ill_forced_locate,
     +  stream_$out_of_shared_cursors,
     +  stream_$bad_shared_cursor_refcnt,
     +  stream_$xp_buf_too_small,       stream_$illegal_param_comb,
     +  stream_$dir_not_found,          stream_$never_closed,
     +  stream_$stream_not_found,       stream_$sio_not_local,
     +  stream_$not_thru_link,          stream_$no_such_version,
     +  stream_$object_read_only
      integer*2
     +  stream_$c60,                    stream_$c100
C---Error status values for streams
      parameter (
     +  stream_$not_open = 1,
     +  stream_$illegal_operation = 2,
     +  stream_$from_strid_not_open = 3,
     +  stream_$no_avail_target = 4,
     +  stream_$cant_switch = 5,
     +  stream_$illegal_obj_type = 6)
      parameter (
     +  stream_$no_more_streams = 7,
     +  stream_$concurrency_violation = 8,
     +  stream_$end_of_file = 9,
     +  stream_$insuff_memory = 10,
     +  stream_$perm_file_needs_name = 11,
     +  stream_$put_bad_rec_len = 12)
      parameter (
     +  stream_$internal_fatal_err = 13,
     +  stream_$already_exists = 14,
     +  stream_$illegal_w_var_lgth_recs = 15,
     +  stream_$bad_pos_on_rec_seek = 16,
     +  stream_$BOF_err = 17)
      parameter (
     +  stream_$bad_char_seek = 18,
     +  stream_$bad_open_XP = 19,
     +  stream_$bad_count_field_in_file = 20,
     +  stream_$name_not_found = 21,
     +  stream_$bad_file_hdr = 22)
      parameter (
     +  stream_$bad_location = 23,
     +  stream_$inquire_type_err = 24,
     +  stream_$name_confusion = 25,
     +  stream_$id_oor = 26,
     +  stream_$object_not_found = 28)
      parameter (
     +  stream_$illegal_pad_close = 30,
     +  stream_$illegal_name_redefine = 31,
     +  stream_$obj_deleted = 32,
     +  stream_$name_reqd = 33,
     +  stream_$EOF_pad_put_err = 34,
     +  stream_$bad_related_pad = 35)
      parameter (
     +  stream_$resource_lock_err = 36,
     +  stream_$illegal_pad_create_type = 37,
     +  stream_$internal_mm_err = 38,
     +  stream_$read_only_err = 39,
     +  stream_$replace_lgth_err = 40,
     +  stream_$redefine_pad_err = 41,
     +  stream_$something_failed = 42)
      parameter (
     +  stream_$device_must_be_local = 43,
     +  stream_$no_rights = 44,
     +  stream_$insufficient_rights =45,
     +  stream_$invalid_data = 46,
     +  stream_$no_table_space = 47,
     +  stream_$need_move_mode = 48,
     +  stream_$ill_forced_locate = 49)
      parameter (
     +  stream_$out_of_shared_cursors = 50,
     +  stream_$bad_shared_cursor_refcnt = 51,
     +  stream_$xp_buf_too_small = 52,
     +  stream_$illegal_param_comb = 53,
     +  stream_$dir_not_found = 54,
     +  stream_$never_closed = 55,
     +  stream_$stream_not_found = 56,
     +  stream_$sio_not_local = 57,
     +  stream_$not_thru_link = 58,
     +  stream_$no_such_version = 59,
     +  stream_$object_read_only = 60)
C  -  non-fatal errors (warnings); call succeeded if these are returned!
      parameter (
     +  stream_$file_trouble_warning = -1,
     +  stream_$inquire_warning = -2,
     +  stream_$close_anomaly = -3,
     +  stream_$part_rec_warn = -4,
     +  stream_$cant_delete_old_name = -5)
C  -  error codes which are for TEMPORARY IMPLEMENTATION RESTRICTIONS on
      parameter (
     +  stream_$c60 = 101,
     +  stream_$c100 = 105)
C---stream_$parm1_t : first parameter used by stream_$seek
      integer*2 stream_$key, stream_$rec, stream_$chr, stream_$EOF
      parameter (
     +             stream_$key = 0,
     +             stream_$rec = 1,
     +             stream_$chr = 2,
     +             stream_$EOF = 3)
C---stream_$parm2_t : second parameter used by stream_$seek
      integer*2 stream_$relative, stream_$absolute
      parameter (
     +             stream_$relative = 0,
     +             stream_$absolute = 1)
C---stream_$opos_t : open/create position and read/write parameter
      integer*2
     +             stream_$read, stream_$write, stream_$overwrite,
     +             stream_$update, stream_$append, stream_$make_backup
      parameter (
     +             stream_$read = 0,
     +             stream_$write = 1,
     +             stream_$overwrite = 2,
     +             stream_$update = 3,
     +             stream_$append = 4,
     +             stream_$make_backup = 5)
C---stream_$omode_t : open/create concurrency mode specifier
      integer*2 stream_$no_conc_write,
     +  stream_$controlled_sharing,
     +  stream_$unregulated
      parameter (
     +  stream_$no_conc_write = 0,
     +  stream_$controlled_sharing = 1,
     +  stream_$unregulated = 2)
C---stream_$fconc_t : file concurrency attribute in stream header
      integer*2
     +  stream_$N_or_1,
     +  stream_$N_and_1,
     +  stream_$N_and_N,
     +  stream_$strict_N_or_1
      parameter (
     +  stream_$N_or_1 = 0,
     +  stream_$N_and_1 = 1,
     +  stream_$N_and_N = 2,
     +  stream_$strict_N_or_1 = 3)
C---stream_$cc_t : carriage control convention (in stream header)
      integer*2
     +  stream_$Apollo_cc,
     +  stream_$F77_cc
      parameter (
     +  stream_$Apollo_cc = 0,
     +  stream_$F77_cc = 1)
C---stream_$rtype_t : record type
      integer*2
     +  stream_$V1,
     +  stream_$F2,
     +  stream_$UNDEF
      parameter (
     +  stream_$V1 = 0,
     +  stream_$F2 = 1,
     +  stream_$UNDEF = 2)
C---stream_$IR_opt : inquire/redefine option parameter
      integer*2
     +  stream_$use_strid,
     +  stream_$name_conditional,
     +  stream_$name_unconditional
      parameter (
     +  stream_$use_strid = 0,
     +  stream_$name_conditional = 1,
     +  stream_$name_unconditional = 2)
C
C---stream_$ec_key_t : stream_$get_ec parameter
C
      integer*2 stream_$getrec_ec_key
      parameter (
     +  stream_$getrec_ec_key = 0)
C
C
C---stream_$inquire_mask_t : input mask for inquire (bits 0..22 used pre
C
C     integer*4 stream_$inquire_mask_t
C
C---stream_$redef_mask_t : input mask for redefine (only 1..11,21,22 in
C
C     integer*4 stream_$inquire_mask_t
C
C
C---values to plug into stream_$inquire_mask_t and stream_$redef_mask_t
C                   to use to test error_mask outputs
      integer*4
     +  stream_$IRm_strid,
     +  stream_$IRm_name,
     +  stream_$IRm_rec_lgth,
     +  stream_$IRm_temporary,
     +  stream_$IRm_explicit_type,
     +  stream_$IRm_AB_flag,
     +  stream_$IRm_explicit_ML,
     +  stream_$IRm_CC
      integer*4
     +  stream_$IRm_rec_type,
     +  stream_$IRm_conc,
     +  stream_$IRm_oconc,
     +  stream_$IRm_opos,
     +  stream_$IRm_pre_exist,
     +  stream_$IRm_hdr_lgth,
     +  stream_$IRm_file_length,
     +  stream_$IRm_seek_key
      integer*4
     +  stream_$IRm_cur_rec_len,
     +  stream_$IRm_cur_rel_rec_no,
     +  stream_$IRm_blks_used,
     +  stream_$IRm_dtu,
     +  stream_$IRm_dtm,
     +  stream_$IRm_otype,
     +  stream_$IRm_sparse,
     +  stream_$IRm_forced_locate,
     +  stream_$IRm_close_on_exec,
     +  stream_$IRm_ndelay,
     +  stream_$IRm_append_mode
      parameter (
     +  stream_$IRm_strid=1,            stream_$IRm_name=2,
     +  stream_$IRm_rec_lgth=4,         stream_$IRm_temporary=8,
     +  stream_$IRm_explicit_type=16#10,stream_$IRm_AB_flag=16#20,
     +  stream_$IRm_explicit_ML=16#40,  stream_$IRm_CC=16#80,
     +  stream_$IRm_rec_type=16#100,    stream_$IRm_conc=16#200,
     +  stream_$IRm_oconc=16#400,       stream_$IRm_opos=16#800)
      parameter (
     +  stream_$IRm_pre_exist=16#1000,  stream_$IRm_hdr_lgth=16#2000,
     +  stream_$IRm_file_length=16#4000,stream_$IRm_seek_key=16#8000,
     +  stream_$IRm_cur_rec_len=16#10000,
     +  stream_$IRm_cur_rel_rec_no=16#20000,
     +  stream_$IRm_blks_used=16#40000,
     +  stream_$IRm_dtu=16#80000,       stream_$IRm_dtm=16#100000,
     +  stream_$IRm_otype=16#400000,    stream_$IRm_sparse=16#200000,
     +  stream_$IRm_forced_locate=16#4000000,
     +  stream_$IRm_close_on_exec=16#800000,
     +  stream_$IRm_ndelay=16#1000000,
     +  stream_$IRm_append_mode=16#2000000)
C---stream_$SK_t : seek key used in stream_$seek calls, returned by stre
C
C      should be declared to be integer*4, dimension(3)
C
C
c             { attribute record for inquire & redefine calls }
C------
C
C
C
C     stream_$IR_rec_t = packed record
c               {  0 }  strid : stream_$id_t;       { id of stream curre
C
c        { ****** THE FOLLOWING FIELDS (1..11,21,22) CAN BE REDEFINED **
C
c               {  1 }  obj_namlen : pinteger;      { ....and name itsel
C
c        { ******   THE FOLLOWING FIELDS (2..9,21,22) SHOULD BE PASSED I
C
C   ******    INQUIRE/REDEFINE COMBINATION TO "DUPLICATE" FILE TYPE    *
c               {  2 }  rec_lgth : linteger;        { largest or fixed r
C
c               {  3 }  temporary : boolean;        { temporary or perma
C
c               {  4 }  explicit_type : boolean;    { if true, streams m
C
C                                              fixed recs to variable if
C                                              sized record is stored, b
C                                              enforce fixed constraint
c               {  5 }  AB_flag : boolean;          { if true, data is A
C
c               {  6 }  explicit_ML : boolean;      { if true, only move
C
c                                                   { locate mode I/O wi
C
C                unused1 : set of 0..1;
c               {  7 }  CC : stream_$cc_t;          { type of carriage c
C
C                                              followed in this file }
C                unused2 : set of 0..2;
c               {  8 }  rec_type : stream_$rtype_t; { fix, var, or undef
C
C                unused3 : set of 0..1;
c               {  9 }  conc : stream_$fconc_t;     { concurrency attrib
C
C                unused4 : set of 0..1;
c               { 10 }  oconc : stream_$omode_t;    { concurrency
C
c                                                   { constraint specifi
C
C                                              at open time }
C                unused5 : set of 0..1;
c               { 11 }  opos : stream_$opos_t;     { initial position &
C
c                                                  { read or write mode
C
c               { 21 } {sparse:boolean; ...actual field is below...}
C
c               { 22 } {otype:uid_t; ...actual field is below...}
C
c               { 23 } {close_on_exec: boolean; ...actual field is below
C
c               { 24 } {ndelay: boolean; ...actual field is below...}
C
c               { 25 } {append_mode: boolean; ...actual field is below..
C
c               { 26 } {forced_locate: boolean; ...actual field is below
C
c        { ****** END OF REDEFINE-ABLE FIELDS ****** }
C
c               { 12 }  pre_exist : boolean;       { "old" file? }
C
c                                                  { nxt field needs wor
C                unused6 : set of 0..21;
c               { 13 }  hdr_lgth : pinteger;       { lgth of hdr at star
C
c               { 14 }  file_lgth : linteger;      { TOTAL file lgth in
C
c               { 15 }  seek_key : stream_$SK_t;   { current position po
C
c               { 16 }  cur_rec_len : integer32;   { size of current rec
C
c               { 17 }  cur_rel_rec_no : linteger; { IFF fix lgth recs }
C
c               { 18 }  blks_used : linteger;      { disk blks currently
C
c               { 19 }  dtu : clockh_t;            { date/time used (fro
C
c               { 20 }  dtm : clockh_t;            { date/time modified
C
c               { 22 }  otype : uid_t;             { type of object (fro
C
c               { 21 }  sparse : boolean;          { file allocation may
C
C                unused7 : set of 0..26;
c               { 26 }  forced_locate: boolean;
C
c               { 23 }  close_on_exec: boolean;    { if true, stream wil
C
c               { 24 }  ndelay: boolean;
C
c               { 25 }  append_mode: boolean;      { if true, seek key i
C
C                unused8 : linteger;
c               {  1 }  obj_name : name_$pname_t;
C
C
c                        {  +++  DENOTES FIELD THAT CANNOT BE
C
C                         MADE AVAILABLE UNLESS STREAM IS OPEN }
C
C
c                       {  FIELDS 2..17 REQUIRE THAT FILE BE MAPPED
C
C                          OR THAT STREAM BE OPEN....   }
c                   { inquire/redefine attribute record }
C     end;
C
C
C
C
C
C
C
C ----- Force-Write Declarations
C
      integer*2 stream_$fw_file,
     +          stream_$fw_dir
      parameter (stream_$fw_file = 1,
     +           stream_$fw_dir  = 2)
C
C
C
C
C
C
C ----- Directory Declarations
C
      integer*2 stream_$dir_enttype_file,
     +          stream_$dir_enttype_link
      parameter (stream_$dir_enttype_file  = 1,
     +           stream_$dir_enttype_link  = 3)
C
C
C
%list
c
c     table de couleur
      real r(0:2),v(0:2),b(0:2)
      INTEGER NBCOLO
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(*),ICODOP,I1,I2,I3
      CHARACTER *(*)STRING
C
      INTEGER TYPE,EPAIS,TAILLE,INDEX
      INTEGER IDIF,XX,YY,I,J,IX(2),IY(2),ii
      REAL COEF,SENS,PI,DELTAX,DELTAY,nx,ny,dx,dy,dd1,dd
      INTEGER STREAM
      CHARACTER*64 BUF
      INTEGER HIY,EXTRA,LOY,HIX,LOX,EXTRAX,EXTRAY
      INTEGER MASQ2,MASQ5
      PARAMETER (MASQ2=3,MASQ5=31)
C
      CHARACTER*1 ESC,FF,GS,US
      INTEGER BIT6,BIT7
C                                               \
C
c      PARAMETER(ESC=CHAR(27),FF=CHAR(12),GS=CHAR(29),US=CHAR(31))
      PARAMETER(BIT6=2**5,BIT7=2**6)
C
      CHARACTER*256 NAME,NAMFIL*22
      CHARACTER*4 DEVOFF
      CHARACTER*3 DEVON
      INTEGER STATUS,IOS,COLOR
      LOGICAL TRACER
C
      DATA R/1.,1.,0./,V/1.,0.,0./,B/1.,0.,1./
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
c                                {interrogation du device}
      if(icodop.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    icodop.eq.-1)then
          call wchari(i1,'PLOTTER TEKTRONIX (quasi compatible 4014)')
          return
c                                       { definition des parametre d'app
        elseif(icodop.eq.-2)then
          return
c                                       { parametres par defauts ( sans
        elseif(icodop.eq.-3)then
          return
        endif
      endif
      PRINT*,'ERREUR PERIF9 PLOTTER TEKTRONIX . CODOP INCONNU',ICODOP
      RETURN
1     CONTINUE
C     INITIALISATION
C
C     ICH(1)=NUMERO DE FICHIER
      PRINT*,'INITIALISATION PERIF9 QUI EST LE PLOTTER TEKTRONIX'
      ESC=CHAR(27)
      FF=CHAR(12)
      GS=CHAR(29)
      US=CHAR(31)
      TRACER =.FALSE.
      PI=3.141592
      COEF=4095./40.
      EPAIS=1
      COLOR=1
      DELTAY = 0
      DELTAX = 0
      DEVOFF=ESC //'AF' // US
      DEVON=ESC // 'AE'
C     OUVERTURE DU FICHIER: DEMANDE D'UNE UNITE LOGIQUE DE LIBRE
C                           DEMANDE D'UN NOM DE LIBRE
      NAMFIL='/tmp/                 '
      i=0
6789  continue
      i=i+1
      CALL GETUNF(STREAM,NAMFIL(1:18),NAMFIL(19:22))
      PRINT*,' ETIQUETTE LOGIQUE=',STREAM,'  NOM FICHIER=',NAMFIL
      OPEN(STREAM,FILE=NAMFIL,FORM='UNFORMATTED',STATUS='NEW',
     +        IOSTAT=IOS)
      PRINT*,'PERIF9:RESULTAT DU OPEN IOSTAT=',IOS
      if(ios.ne.0) then
        print *,'PERIF9:fatal erreur a l''ouverture du fichier'
        call print_error('perif9',ios)
        if(i.lt.64)goto 6789
        PRINT*,'On abandonne apres 64 essais infructueux'
        CALL TILT
      endif
C     PLOTTER ON
      CALL WRIPLO(DEVON,STREAM)
C     RESETS
      CALL WRIPLO( ESC // 'ACC1' ,STREAM)
      CALL WRIPLO( ESC // 'AN0',STREAM)
C     MATERIALISATION DE LA FENETRE
      CALL WRIPLO(ESC // 'ACB',STREAM)
      SENS=0.
      CALL WRIPLO(ESC // 'AJ0' ,STREAM)
      TAILLE=0.61
      CALL WRIPLO(ESC // 'ABH0.61,0.61',STREAM)
C         TRACE TRAITS CONTINUE NORMAUX
      TYPE=0
      CALL  WRIPLO(ESC // 'ABL0' ,STREAM)
      CALL WRIPLO(US ,STREAM)
      NBCOLO=3
      RETURN
C
2     CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITEE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      color=min(max(i3,0),2)
      IF(color.EQ.0)THEN
        RETURN
      elseIF(color.EQ.1)THEN
C       PLUME 1
        COLOR=1
        CALL WRIPLO(ESC // 'ABP1',STREAM)
      ELSE
C       PLUME 2
        COLOR=2
        CALL WRIPLO(ESC // 'ABP2',STREAM)
      ENDIF
      CALL WRIPLO(US ,STREAM)
      RETURN
C
3     CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      TYPE=I1
      IF(V1(1).GE.0) EPAIS=MAX(1,INT(V1(1)*COEF/40.))
      IF(TYPE.LT.0)RETURN
      IF(TYPE.GE.0) TYPE=MAX(MIN(I1,4),0)
      IF(TYPE.EQ.0)THEN
        CALL WRIPLO(ESC // 'ABL0',STREAM)
      ELSE
        WRITE(BUF,'(I1)')TYPE
        CALL WRIPLO(ESC // 'ABD' // BUF(1:1) // ',1',STREAM)
        CALL WRIPLO(ESC // 'ABS25' ,STREAM)
        CALL WRIPLO(ESC // 'ABL1' ,STREAM)
      ENDIF
      CALL WRIPLO(US ,STREAM)
      RETURN
C
4     CONTINUE
C    LIGNE
C     V1,V2  EXTREMITES DE LA LIGNE (REAL)
      IF(TYPE.LT.0.OR.COLOR.EQ.0)RETURN
C        DEBUT DU TRAIT
      IX(1)=MAX(MIN(4095.,V1(1)*COEF),0.)
      IY(1)=MAX(MIN(4095.,V1(2)*COEF),0.)
C          FIN DU TRAIT
      IX(2)=MAX(MIN(4095.,V2(1)*COEF),0.)
      IY(2)=MAX(MIN(4095.,V2(2)*COEF),0.)
      CALL WRIPLO(GS ,STREAM)
      CALL TKTHLI(IX,IY,EPAIS,STREAM)
      CALL WRIPLO(US,STREAM)
      TRACER=.TRUE.
      RETURN
C
5     CONTINUE
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     STRING=TEXT
      IF(TYPE.LT.0.OR.COLOR.EQ.0)RETURN
      if(i1.ne.1)then
c        centrage :deplacement normal
        nx=-sin(sens*pi/180.)*taille*deltay
        ny= cos(sens*pi/180.)*taille*deltay
c        centrage : deplacement longitudinal
        dx=cos(sens*pi/180.)*i1*taille*deltax
        dy=sin(sens*pi/180.)*i1*taille*deltax
        XX=(V1(1)-dx-nx)*COEF
        YY=(V1(2)-dy-ny)*COEF
      else
        XX=V1(1)*COEF
        YY=V1(2)*COEF
      endif
      XX=MAX(MIN(4095,XX),0)
      YY=MAX(MIN(4095,YY),0)
C     POSITIONNEMENT DU TEXTE
      HIY=RSHFT(YY,7)           +BIT6
      HIX=RSHFT(XX,7)           +BIT6
      EXTRAY=AND(YY,MASQ2)
      EXTRAX=AND(XX,MASQ2)
      EXTRA=EXTRAX+4*EXTRAY     +BIT6+BIT7
      LOY=AND(RSHFT(YY,2),MASQ5)+BIT6+BIT7
      LOX=AND(RSHFT(XX,2),MASQ5)     +BIT7
      CALL WRIPLO(GS ,STREAM)
      CALL WRIPLO(CHAR(HIY) // CHAR(EXTRA) //CHAR(LOY) //
     +            CHAR(HIX) // CHAR(LOX) ,STREAM)
      CALL WRIPLO(US ,STREAM)
      IF(I1.EQ.1
     +    .AND.(STRING(1:1).EQ.'.'
     +    .OR.STRING(1:1).EQ.'+'
     +    .OR.STRING(1:1).EQ.'*'
     +    .OR.STRING(1:1).EQ.'o'
     +    .OR.STRING(1:1).EQ.'X'
     +    .OR.STRING(1:1).EQ.'x'
     +    .OR.STRING(1:1).EQ.'O'))THEN
C        PRINT*,'UN CARACTER CENTRE:',STRING(1:1)
        NAME(1:1)=STRING(1:1)
        CALL WRIPLO( ESC // 'AAP' // NAME(1:1) // ' ',STREAM)
      ELSE
C        PRINT*,'CHAINE:',STRING(1:I1)
        NAME=' '
        II=MIN(I1,250)
        NAME(1:II)=STRING(1:II)
        CALL WRIPLO( ESC // 'AP"' // NAME(1:II) // '"' ,STREAM)
      ENDIF
      CALL WRIPLO(US ,STREAM)
      TRACER=.TRUE.
      RETURN
6     CONTINUE
C     DEBUT AS
C     I1=NOM
      RETURN
7     CONTINUE
C     FIN AS
      RETURN
8     CONTINUE
C     CARACTERISTIQUE DE TRACE DU TEXTE
C     V1(1)=TAILLE DU TEXTE EN CENTIMETRES
C     V2(1)=SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C     I1=JEUX
      SENS=AMOD(V2(1),2.*PI)
      SENS=ANINT(SENS*90.)
      IF(SENS.LT.0.)THEN
        SENS=360.-SENS
      ENDIF
      IF(V1(1).LT.0)RETURN
      TAILLE=V1(1)
      WRITE(BUF,'(F6.3)')V1(1)/0.61
      CALL WRIPLO(ESC // 'ABH' // BUF(:6) // ',' // BUF(:6),STREAM)
      WRITE(BUF,'(I3)')INT(SENS)
      IF(INT(SENS).LT.10)THEN
        I=3
      ELSEIF(INT(SENS).LT.100)THEN
        I=2
      ELSE
        I=3
      ENDIF
      CALL WRIPLO(ESC // 'AJ' // BUF(I:3) ,STREAM)
      CALL WRIPLO(US ,STREAM)
      RETURN
C
9     CONTINUE
C     DEBUT DE FACETTE
      RETURN
C
10    CONTINUE
C     FIN DE FACETTE
      RETURN
C
11    CONTINUE
C     CLEAN DE L'ECRAN
      IF(TRACER) THEN
      TRACER =.FALSE.
      CALL WRIPLO(ESC // 'ABC',STREAM)
C     MATERIALISATION DE LA FENETRE
      CALL WRIPLO(ESC // 'ACB',STREAM)
      CALL WRIPLO(US ,STREAM)
      ENDIF
      RETURN
12    CONTINUE
C     DISPLAY DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
13    CONTINUE
C     OPEN DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
14    CONTINUE
C     CLOSE
      RETURN
15    CONTINUE
C     KILL DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
16    CONTINUE
C     REMOVE DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
17    CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO= TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
      V1(1)=0.
      V1(2)=40.
      V1(3)=0.
      V1(4)=27.7
      RETURN
C
18    CONTINUE
C     TESTE SI LE SEGMENT EXISTE
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C     RENVOIE DANS I2 :
C            0 SI NOM EXISTE
C            #0 SI NOM N'EXISTE PAS
      RETURN
C
19    CONTINUE
C     RENVOIE LE NOM DU SEGMENT SUIVANT
C     EN ENTREE:
C       I1=1 INITIALISATION DE LA RECHERCHE DES NOMS
C       I1=0 NOM SUIVANT
C     EN SORTIE:
C       I2=0 SI LA CLE SUIVANTE EXISTE
C       I2=1 S'IL N|Y A PLUS DE CLE
C       ICH(1)..(3) =NOM DE LA CLE
20    CONTINUE
C     UPDATE DES MODIFICATIONS
      RETURN
C
21    CONTINUE
C     FIN
C     CLEAN DE L'ECRAN
      IF(TRACER) THEN
       TRACER =.FALSE.
       CALL WRIPLO(ESC // 'ABC',STREAM)
C      PLOTTER OFF
      ENDIF
      CALL WRIPLO(DEVOFF,STREAM)
C     FERMETURE DU FICHIER
      CLOSE(STREAM)
      RETURN
C
22    CONTINUE
C     STEREO  I1=1 (OUI) I1=0 (NON)
      i2=-1
      RETURN
23    CONTINUE
C      INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
         V1(1)=R(COLOR)
         V2(1)=V(COLOR)
         V3(1)=B(COLOR)
       RETURN
24    CONTINUE
C     SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
      DD=1.E+30
      DO 2400 I=0,NBCOLO
        DD1=max(abs(V1(1)-R(I)),abs(V2(1)-V(I)),abs(V3(1)-B(I)))
        IF(DD1.LT.DD)THEN
          COLOR=I
          DD=DD1
        ENDIF
2400  CONTINUE
      IF(COLOR.EQ.0)THEN
        RETURN
      ELSEIF(COLOR.EQ.1)THEN
C       PLUME 1
        CALL WRIPLO(ESC // 'ABP1',STREAM)
      ELSE
C       PLUME 2
        CALL WRIPLO(ESC // 'ABP2',STREAM)
      ENDIF
      CALL WRIPLO(US ,STREAM)
      RETURN
25    CONTINUE
C     INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
      I1=NBCOLO
      RETURN
26    CONTINUE
c     settbc: in:
c              v1(1:),v2(1:),v3(1:),i1,i2
c             out:
c              i3
c             force v1(1:),v2(1:),v3(1:) [0..1] dans la table de couleur
c                   entre les indices i1 et i2 inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             renvoie i3=0 si table modifiable sinon i3#0
c        print*,'perif9 table de couleur non modifiable'
        i3=-1
      RETURN
27    continue
c     inqtbc: in:
c               i1,i2
c             out
c               v1(1:),v2(1:),v3(1:)
c             renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES I1 ET I2
C             INCLUS
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             on renvoie i2-i1+1 valeurs
c             remarque: pour i1=0 on a la couleur du fond
       j=0
       DO 2701 I=I1,I2
         j=j+1
         v1(j)=r(i)
         v2(j)=v(i)
         v3(j)=b(i)
2701   continue
      RETURN
28    continue
c--------  clip hard ------------
c     v1(1:4)
      RETURN
29    continue
c     inqfac: i1=0 si effacement selectif
      i1=1
      return
30    continue
c     inqcur: i1=0 si existe des entrees
      i1=1
      return
31    CONTINUE
C     INQMQT: I1=0 SI QUALITEE MAX DU TEXT EST HARD_WARE
C             I1=1 SI QUALITEE MAX DU TEXT EST SOFT_WARE
      I1=1
      RETURN
32    CONTINUE
C     CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
      DELTAX = V1(1)
      DELTAY = V1(2)
      RETURN
33    continue
c      inquire du nombre maxi de segments geres---------- ( S.P. INQSGM)
c         out: i1=nombre maxi de segments geres ( 0= aucun )
c     si i1 >0 cela signifie que l'on gere correctement TOUTES les instr
c                                                       ======
c                   12   dsplay
c                   13   openg
c                   14   closeg
c                   15   kill
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
       i1=0
      return
34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=color
      return
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX  1 | 2 )
      PRINT*,'PAS DE HARD-COPY POUR PERIF9!'
      RETURN

36    continue
c     commentaire dans string(1:i1)
c      print*,'%%%%%% ',string(1:i1),' %%%%%%'
      return
      END
