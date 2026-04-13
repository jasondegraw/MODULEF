      integer function recl_rec_f(name)
%include '/sys/ins/ms.ins.ftn'
      character name*(*)
      integer*4 lpointe,pointe,lg,st
      pointer /pointe/lg
      recl_rec_f=0
      lpointe=4*(32+1)
      lname = index(name,' ') - 1
      if (lname.lt.0) lname = len(name)
      ipt=ms_$mapl(name(1:lname),int2(lname),0,lpointe,ms_$nr_xor_1w
     &                 ,ms_$r,.true.,lpmap,st)
c      print *,' lpointe = ',lpmap
      if(st.ne.0) then
        print *,'ERREUR : ms_$mapl ',name,' ',lpointe
        goto 10
      endif
      pointe=ipt+32
      irec=0
5     continue
      recl_rec_f = lg - 4
      call ms_$unmap(ipt,lpmap,st)
        if(st.ne.0) then
          call error_$print(st)
          print *,' erreur : ms unmap ',pointe,lpointe
        endif
      return
10    continue
      call error_$print(st)
      end
