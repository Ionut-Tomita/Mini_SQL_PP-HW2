object Queries {

  def killJackSparrow(t: Table): Option[Table] = queryT(PP_SQL_Table_Filter(Some(t), "FILTER", Field("name", _ != "Jack")))
  
  def insertLinesThenSort(db: Database): Option[Table] = queryT(PP_SQL_Table_Sort(queryT(PP_SQL_Table_Insert(queryDB(PP_SQL_DB_Select(queryDB(PP_SQL_DB_Create_Drop(Some(db), "CREATE", "Inserted Fellas")), "SELECT", List("Inserted Fellas"))).get.getTable("Inserted Fellas"), "INSERT", List(
    Map("name" -> "Ana", "age" -> "93", "CNP" -> "455550555"),
    Map("name" -> "Diana", "age" -> "33", "CNP" -> "255532142"),
    Map("name" -> "Tatiana", "age" -> "55", "CNP" -> "655532132"),
    Map("name" -> "Rosmaria", "age" -> "12", "CNP" -> "855532172")
  ))), "SORT", "age"))
  
  def youngAdultHobbiesJ(db: Database): Option[Table] = queryT(PP_SQL_Table_Select(queryT(PP_SQL_Table_Filter(queryDB(PP_SQL_DB_Join(Some(db), "JOIN", "People", "name", "Hobbies", "name")).get.getTable("joined"), "FILTER", Field("age", _ < "25").&&(Field("name", _.startsWith("J")).&&(Field("hobby", _ != ""))))), "EXTRACT", List("name", "hobby")))
  
}
