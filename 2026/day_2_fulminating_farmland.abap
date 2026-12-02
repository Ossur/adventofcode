class zzadventofcode2026 definition
  public
  final
  create public .

  public section.
    interfaces: if_oo_adt_classrun.

    class-methods day2
      importing
        i_input  type stringtab
      returning
        value(r_result) type string.

  protected section.
  private section.
endclass.



class zzadventofcode2026 implementation.

  method if_oo_adt_classrun~main.

    final(current_year) = 2026.
    final(current_day) = 2.
    final(data_path) = |/home/ossurj/Code/adventofcode/mitt/{ current_year }/day_{ current_day }_input.txt|.
    final(data_loader) = new zzstring_from_file_loader( ).
    data(input) = data_loader->load_data( data_path ).

    data: lv_start, lv_stop type i.

    case current_day.
      when 2.
        final(test_input_1) = value stringtab(
          ( `roygbv` )
        ).

        final(test_input_2) = value stringtab(
          ( `vbgyor` )
        ).

        final(test_input_3) = value stringtab(
          ( `vvvvvv` )
        ).
        get run time field lv_start.
        out->write( day2( test_input_1 ) ).
        out->write( day2( test_input_2 ) ).
        out->write( day2( test_input_3 ) ).
        get run time field lv_stop.
        out->write( | Time: { lv_stop - lv_start } | ).


        get run time field lv_start.
        out->write( day2( input ) ).
        get run time field lv_stop.
        out->write( | Time: { lv_stop - lv_start } | ).
        
        " Part 2 is just the length of the string -1 (becuse it starts at the first element times six. 
        " Then subtract 1 for every missing type of " waypoint. 
        " Just do it in the browser with search and javascript console for the length
    endcase.
  endmethod.


  METHOD day2.
    DATA waypoint           TYPE c LENGTH 1.
    DATA waypoint_kind      TYPE i VALUE 0.
    DATA last_waypoint_kind TYPE i.

    FINAL(path) = i_input[ 1 ].
    FINAL(lv_length) = strlen( path ).
    DATA(distance) = 0.
    DATA(l_idx) = 0.
    DO strlen( path ) TIMES.
      last_waypoint_kind = waypoint_kind.
      waypoint = path+l_idx(1). " the ABAP substring syntax... wild stuff
      CASE waypoint.
        WHEN 'r'.
          waypoint_kind = 0.
        WHEN 'o'.
          waypoint_kind = 1.
        WHEN 'y'.
          waypoint_kind = 2.
        WHEN 'g'.
          waypoint_kind = 3.
        WHEN 'b'.
          waypoint_kind = 4.
        WHEN 'v'.
          waypoint_kind = 5.
      ENDCASE.
      distance += ( waypoint_kind - last_waypoint_kind ).
      IF last_waypoint_kind >= waypoint_kind.
        distance += 6.
      ENDIF.
      l_idx += 1.
    ENDDO.
    RETURN |{ distance }|.
  ENDMETHOD.

endclass.
