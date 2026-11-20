proc check_elem {elem name value} {
  vhpi::assert {[string equal -nocase [vhpi::get_str Name $elem] $name]}
  vhpi::assert {[string equal -nocase [vhpi::get_str CaseName $elem] $name]}
  vhpi::assert {[string equal -nocase [vhpi::get_str FullName $elem] ":vhpi37:$name"]}
  vhpi::assert {[vhpi::get_value $elem] == $value}
}

set root [vhpi::handle RootInst 0]
foreach {array names values} {
  up   {up(16) up(17) up(18) up(19)}         {100 101 102 103}
  down {down(47) down(46) down(45) down(44)} {200 201 202 203}
  neg  {neg(-4) neg(-3) neg(-2) neg(-1)}     {300 301 302 303}
  mat  {mat(1,5) mat(1,4) mat(2,5) mat(2,4)} {10 11 12 13}
} {
  set signal [vhpi::handle_by_name $array $root]
  set elements [vhpi::iterate IndexedNames $signal]
  vhpi::assert {[llength $elements] == [llength $names]}
  for {set i 0} {$i < [llength $names]} {incr i} {
    set name [lindex $names $i]
    set value [lindex $values $i]
    check_elem [vhpi::handle_by_index IndexedNames $signal $i] $name $value
    check_elem [lindex $elements $i] $name $value
  }
}
