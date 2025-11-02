type Row = Map[String, String]
type Tabular = List[Row]

  case class Table (tableName: String, tableData: Tabular) {

  override def toString: String = {
    val headerStr = header.mkString(",")
    val dataStr = tableData.map(row => row.values.mkString(",")).mkString("\n")
    s"$headerStr\n$dataStr"
  }

  def insert(row: Row): Table =
    if (!tableData.contains(row)) {
      val newTable = tableData :+ row
      Table(tableName, newTable)
    } else this
    
    
  def insertRows(rows: List[Row]): Table =
    rows.foldLeft(this)((table, row) => table.insert(row))


    
  def delete(row: Row): Table =
    val newTable = tableData.filter(_ != row)
    Table(tableName, newTable)

    
  def sort(column: String): Table = {
    val newTable = tableData.sortBy(row => row(column))
    Table(tableName, newTable)
  }

    
  def update(f: FilterCond, updates: Map[String, String]): Table =
    val newTable = tableData.map(row => if (f.eval(row).contains(true)) row ++ updates else row)
    Table(tableName, newTable)
    
    
  def filter(f: FilterCond): Table =
    val newTable = tableData.filter(row => f.eval(row).contains(true))
    Table(tableName, newTable)
    
    
  def select(columns: List[String]): Table =
    val newTable = tableData.map(row => row.filter((key, _) => columns.contains(key)))
    Table(tableName, newTable)
    
    
  def extract(column: String, value: String): Row =
    tableData.find(row => row(column) == value).get


  def header: List[String] = tableData.head.keys.toList
  def data: Tabular = tableData
  def name: String = tableName

  def apply(index: Int): Option[Row] =
    Some(tableData(index))

}

object Table {
  def apply(name: String, s: String): Table = {
    val lines = s.split("\n").toList
    val header = lines.head.split(",").toList
    val data = lines.tail.map(line => header.zip(line.split(",")).toMap)
    Table(name, data)
  }
}

extension (table: Table) {
  def todo(i: Int): Table = {
    table(i) match {
      case Some(row) => Table(table.name, List(row))
      case None => Table(table.name, List.empty)
    }
  }
}



