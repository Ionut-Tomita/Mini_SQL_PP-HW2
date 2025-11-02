case class Database(tables: List[Table]) {
  override def toString: String = tables.mkString("\n")
  
  def create(tableName: String): Database =
    val table = Table(tableName, List())
    if tables.exists(_.name == tableName) then
      Database(tables)
    else
      Database(tables :+ table)
  
  def drop(tableName: String): Database =
    Database(tables.filterNot(_.name == tableName))

  def selectTables(tableNames: List[String]): Option[Database] =
    val selectedTables = tables.filter(t => tableNames.contains(t.name))
    if selectedTables.length == tableNames.length then
      Some(Database(selectedTables))
    else
      None

  def join(table1: String, c1: String, table2: String, c2: String): Option[Table] = {
    val t1 = tables.find(_.name == table1)
    val t2 = tables.find(_.name == table2)

    (t1, t2) match {
      case (Some(t1), Some(t2)) =>
        val t1Rows = t1.tableData
        val t2Rows = t2.tableData

        // Obținem numele coloanelor pentru tabelul final
        val finalColumns = t1Rows.headOption.map(_.keys).getOrElse(Set.empty[String]) ++ t2Rows.headOption.map(_.keys).getOrElse(Set.empty[String])


        // Adăugăm rândurile care sunt prezente doar în prima tabelă și nu în a doua
        val onlyInTable1 = t1Rows.filterNot(row1 => t2Rows.exists(row2 => row2(c2) == row1(c1)))
          .map(row => {
            val newRow = finalColumns.map(col => col -> row.getOrElse(col, ""))
            newRow.toMap + (c2 -> row(c1))
          })


        // Îmbinăm rândurile comune
        val joinedRows = t1Rows.flatMap(row1 => {
          val value = row1(c1)
          t2Rows.filter(row2 => row2(c2) == value).map(row2 => {

            // Obținem cheile comune
            val commonKeys = row1.keys.toSet.intersect(row2.keys.toSet)
            val updatedRow = commonKeys.foldLeft(row1 ++ row2) { (acc, key) =>
              // Excludem cheile de îmbinare din actualizare
              if (key != c1 && key != c2) {
                val value1 = row1(key)
                val value2 = row2(key)
                // Concatenăm valorile pentru cheile comune
                val concatenatedValue = if (value1 == value2) value1 else value1 + ";" + value2
                // Actualizăm valoarea cheii
                acc + (key -> concatenatedValue)
              } else {
                acc
              }
            }
            updatedRow
          })
        })


        // Adăugăm rândurile care sunt prezente doar în a doua tabelă și nu în prima
        val onlyInTable2 = t2Rows.filterNot(row2 => t1Rows.exists(row1 => row1(c1) == row2(c2)))
          .map(row => {
            val newRow = finalColumns.map(col => col -> row.getOrElse(col, ""))
            // Adăugăm valoarea din c2 la coloana c1
            newRow.toMap + (c1 -> row(c2))
          })

        // Construim tabelul final
        val tableData = joinedRows ++ onlyInTable1 ++ onlyInTable2

        // salvam valorile din prima coloana
        val firstColumnValues = tableData.map(row => row.headOption.getOrElse(("", ""))._2)
        
        // sterge coloanele c1 si c2
        val tableWithoutc2 = tableData.map(_.removed(c2))
        val tableWithoutc1ANDc2 = tableWithoutc2.map(_.removed(c1))

        // adauga inapoi prima coloana
        val finalTable = tableWithoutc1ANDc2.zip(firstColumnValues).map(row => row._1 + (c1 -> row._2))

        Some(Table("joined", finalTable))

      case _ => None
    }
  }


  def apply(int: Int): Table = tables(int)

  // extrage tabela dupa nume
  def getTable(tableName: String): Option[Table] = tables.find(_.name == tableName)

}
