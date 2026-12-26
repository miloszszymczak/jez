package jez.typed

/** The names of what the compiler makes itself, so that `ApiSuite` can compare the pages with them. */
object MadeByCompiler:
  def dataset: Set[String] = Datasets.operations
  def chunkedDataset: Set[String] = Datasets.chunkedOperations
  def functions: Set[String] = Datasets.aggregates ++ Datasets.windowOnly ++ Set("print", "printch", "input", "inject", "check", "given", "when", "then", "desc")
  def conversions: Set[String] = Bodies.conversions.keySet + "toDecimal" + "toString" + "copy"
  def queries: Set[String] = SqlQueries.operations + "update"
