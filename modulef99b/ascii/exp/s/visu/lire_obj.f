      integer function lire_obj(obj_typ,obj_nom)
      character*(*)  obj_typ , obj_nom
c     lit un objet 
c     returne un pointeur sur les noms ou 0 si le nom existe deja ou si pb de lecture
      include 'td2d.ins'
      include 'bds.ins'
      external get_obj,longg
      integer get_obj,longg
c ======================================================================
      integer i,j,long,ltype,pto,status,token,ptbut,lgen,nfic
      character*128 nomfic,typob,namgen
      character*256 buf
      character*64 exec_file
      integer a_sol       ! adresse du tableau de la solution
      integer typ_sol     ! type de la solution
      integer nbc_sol     ! nombre de champs de la solution
      integer nb_sol      ! nombre d'elements de la solution
      integer dim_sol     ! dimension de l'espace de la solution
      integer codop       ! codop a executer par lec_gb
      real params(mxsktx)  ! parametres pour dialogue avec LEC_GB
                               ! params(1) sert de status si =0 --> OK
                               !                          sinon numero de l'erreur
      character*80 cparams(mxsktx)  
c                  Dans le contexte du resume
c                       cparams= texte explicatif,  il y a params(1) lignes 
c                  Dans le contexte de l'interrogation:
c                       cparams= texte explicatif,  il y a params(2) lignes 
c                  Dans le contexte des erreurs
c                       params(1)=numero de l'erreur
c                       cparams(params(1))=texte de l'erreur  

      integer mxexp
      parameter(mxexp=256)
      character*128 setnam(mxexp)
      integer indx,nbnam,sznam(mxexp)

        
      lire_obj=0
      ltype=longg(obj_typ)
      lgen =longg(obj_nom)
      if(lgen.le.0.or.ltype.le.0)then
        call instxt(outfil,
     +  'LIRE_OBJ:ERREUR: NOM | TYPE de longueur nulle. Abandon!')      #FR
c    +  'LIRE_OBJ:ERROR: NAME | TYPE of nul length. We leave!')         #GB
        call afftxt(outfil)
        call dring
        print*,'LIRE_OBJ:lgen   =',lgen,' ltype=',ltype
        print*,'         obj_typ="',obj_typ,'"'
        print*,'         obj_nom="',obj_nom,'"'
        return 
      endif
      typob =obj_typ(1:ltype)
      namgen=obj_nom(1:lgen)
               
      call expnd(namgen(1:lgen),setnam,nbnam,sznam,mxexp,outfil)

      do indx=1,nbnam
        long=sznam(indx)
        nomfic=setnam(indx)(1:long)
c        print*,'lire_obj:traitement du nom "',nomfic(1:long),'"'
c        print*,'          typob="',typob(1:ltype),'"'
c        print*,'         namgen="',namgen(1:lgen),'"'
        call instxt(outfil,
     +         'traitement du nom "'//nomfic(1:long)//'"')              #FR
c    +         'Treatment of the name "'//nomfic(1:long)//'"')          #GB

      pto=get_obj()   ! demande une place de libre dans l'ensemble des objets 
      lire_obj=pto
      if(pto.le.0)then
        call instxt(outfil
     +     ,'LIRE_OBJ:ERREUR:Trop de noms crees. Abandon')              #FR
c    +     ,'LIRE_OBJ:ERROR:Too many created names. We leave')          #GB
        call afftxt(outfil)
        call dring
        return  ! si plus de place 
      endif
      call instxt(outfil,nomfic(1:long))
      call afftxt(outfil)

      status=0
      typobj(pto)=typob(1:ltype)
      if(typobj(pto).eq.'nopo')then
        call lire_nopo(pto,nomfic(1:long),status)
        if(status.eq.-2)then  ! autre chose que des tetraedres dans la nopo
          exec_file='/tmp/print_file'
          call getunf(nfic,exec_file,' ')
          if(nfic.eq.0)then
            call instxt(outfil,'ERREUR creation de '//exec_file)        #FR
c           call instxt(outfil,'ERROR  creating '//exec_file)           #GB
            call afftxt(outfil)
            call dring
          endif
          close(nfic,status='DELETE')
          call instxt(outfil,'TENTATIVE de conversion en tetraedres')   #FR
c         call instxt(outfil,'TRY to convert in tetraedrons')           #GB
          i=longg(exec_file)
          buf='CONVERTNOPO  '//namobj(pto)(1:lnamobj(pto))
     +             //'.nopo'
          call instxt(outfil,'EXECUTION de'//prefix(1:lprefix)//buf)    #FR
c         call instxt(outfil,'EXECUTION of'//prefix(1:lprefix)//buf)    #GB
          call exec(prefix(1:lprefix)//buf//' > '//exec_file)  ! converti en tetraedres
          call trunit(nfic)
          call ouvrir(nfic,exec_file(1:i),'FORMATTED,OLD',0,status)
          if(status.ne.0)then
            call instxt(outfil,'ERREUR reouverture de '//exec_file(1:i))#FR
c           call instxt(outfil,'ERROR while reopening '//exec_file(1:i))#GB
            call afftxt(outfil)
            call dring
          else
1110        continue
            read(nfic,'(a)',end=1111,err=1111)buf
            call instxt(outfil,buf)
            goto 1110
1111        continue
            close(nfic)
            call exec('rm -f '//exec_file)
          endif
          call instxt(outfil,'RE LECTURE de /tmp/'//nomfic(1:long))     #FR
c         call instxt(outfil,'RE READ of /tmp/'//nomfic(1:long))        #GB
          call lire_nopo(pto,'/tmp/'//nomfic(1:long),status)
          call instxt(outfil
     +          ,'WARNING: On a converti la bd en tetraedres')          #FR
c    +          ,'WARNING: We convert the DB in tetraedrons')           #GB
          call instxt(outfil,'Faire attention si solution aux elements')#FR
c         call instxt(outfil,'Take care if solution at elements')       #GB
          call instxt(outfil,'Le nombre d''elements a ete multiplie')   #FR
c         call instxt(outfil,'The number of elements has been multiply')#GB
          call instxt(outfil,'par 6 ....')                              #FR
c         call instxt(outfil,'by 6 ....')                               #GB
          call dring
        endif
      elseif(typobj(pto).eq.'mail')then
        call lire_mail(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'geom')then
        call lire_geom(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'sd_b')then
        call lire_b(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'fonc')then
        call lire_c(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'blec')then
        call lire_bl(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'coor')then
        call lire_coor(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'msh3')then
        call lire_msh3(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'msh2')then
        call lire_msh2(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'mesh')then
        call lire_mesh(pto,nomfic(1:long),status)
      elseif(typobj(pto).eq.'emc2')then
        call lire_emc2(pto,nomfic(1:long),status)
      else
        call instxt(outfil,'LIRE_OBJ:ERREUR:Mauvais type. Abandon')     #FR
c       call instxt(outfil,'LIRE_OBJ:ERROR:Wrong type. We leave')       #GB
        print*, 'LIRE_OBJ:ERREUR:Mauvais type "',typob(1:4),'"'         #FR
c       print*, 'LIRE_OBJ:ERROR:Wrong type "',typob(1:4),'"'            #GB
        call dring
        lnamobj(pto)=0
        lire_obj=0
      endif
      if(status.ne.0)then
        call instxt(outfil,'LIRE_OBJ: ERREUR EN LECTURE. Abandon')      #FR
c       call instxt(outfil,'LIRE_OBJ: ERROR WHILE READING. We leave')   #GB
        print*,'LIRE_OBJ: ERREUR EN LECTURE. Abandon "'                 #FR
c       print*,'LIRE_OBJ: ERROR WHILE READING. We leave "'              #GB
     +        ,nomfic(1:long),'"'
        call dring
        if(pto.gt.0)then
          lnamobj(pto)=0
        endif
        lire_obj=0
      endif
      call afftxt(outfil)
      enddo   ! fin boucle sur tout les noms expenses
      end
