import scala.io.Source
import scala.util.{Try, Using}

/**
 * Represents a single row of data from the development indicators CSV.
 * Using Option[T] for most fields handles missing or unparsable data.
 */
case class Record(
                   year: Int,
                   countryCode: Option[String],
                   countryName: Option[String],
                   region: Option[String],
                   incomeGroup: Option[String],
                   currencyUnit: Option[String],
                   gdpUsd: Option[Double],
                   population: Option[Double],
                   gdpPerCapita: Option[Double],
                   inflationRate: Option[Double],
                   unemploymentRate: Option[Double],
                   fdiPctGdp: Option[Double],
                   co2EmissionsKt: Option[Double],
                   energyUsePerCapita: Option[Double],
                   renewableEnergyPct: Option[Double],
                   forestAreaPct: Option[Double],
                   electricityAccessPct: Option[Double],
                   lifeExpectancy: Option[Double],
                   childMortality: Option[Double],
                   schoolEnrollmentSecondary: Option[Double],
                   healthExpenditurePctGdp: Option[Double],
                   hospitalBedsPer1000: Option[Double],
                   physiciansPer1000: Option[Double],
                   internetUsagePct: Option[Double],
                   mobileSubscriptionsPer100: Option[Double],
                   calculatedGdpPerCapita: Option[Double],
                   realEconomicGrowthIndicator: Option[Double],
                   econOpportunityIndex: Option[Double],
                   co2EmissionsPerCapitaTons: Option[Double],
                   co2IntensityPerMillionGdp: Option[Double],
                   greenTransitionScore: Option[Double],
                   ecologicalPreservationIndex: Option[Double],
                   renewableEnergyEfficiency: Option[Double],
                   humanDevelopmentComposite: Option[Double],
                   healthcareCapacityIndex: Option[Double],
                   digitalConnectivityIndex: Option[Double],
                   healthDevelopmentRatio: Option[Double],
                   educationHealthRatio: Option[Double],
                   yearsSince2000: Option[Double],
                   yearsSinceCentury: Option[Double],
                   isPandemicPeriod: Option[Double],
                   humanDevelopmentIndex: Option[Double],
                   climateVulnerabilityIndex: Option[Double],
                   digitalReadinessScore: Option[Double],
                   governanceQualityIndex: Option[Double],
                   globalResilienceScore: Option[Double],
                   globalDevelopmentResilienceIndex: Option[Double]
                 )

/**
 * Handles loading and parsing data from the source CSV file.
 */
object DataLoader {

  // Custom CSV parser that handles quoted fields manually (avoids issues with embedded commas)
  private def readCSVLine(line: String): Array[String] = {
    val currentField = new StringBuilder // faster than String concatenation
    var insideQuotes = false
    val allFields = scala.collection.mutable.ArrayBuffer[String]()

    for (ch <- line.toCharArray) {
      if (ch == '\"') {
        insideQuotes = !insideQuotes // toggle quoted state
      } else if (ch == ',' && !insideQuotes) {
        allFields += currentField.result().trim // end of a field
        currentField.clear() // start a new one
      } else {
        currentField += ch
      }
    }
    allFields += currentField.result().trim // add the final field
    allFields.toArray
  }


  // A helper to convert an empty string to None, otherwise Some(string).
  private def toOptionString(s: String): Option[String] =
    if (s.trim.isEmpty) None else Some(s.trim)

  // A safe helper to convert a string to an Option[Double].
  // It returns None if the string is not a valid double, preventing crashes.
  private def toOptionDouble(str: String): Option[Double] =
    Try(str.trim.toDouble).toOption

  // Parses a single line of text into an Option[Record].
  // It returns None if parsing fails for any reason (e.g., non-integer year).
  private def parseRecord(line: String): Option[Record] = Try {
    val fields = readCSVLine(line)
    Record(
      year = fields(0).toInt,
      countryCode = toOptionString(fields(1)),
      countryName = toOptionString(fields(2)),
      region = toOptionString(fields(3)),
      incomeGroup = toOptionString(fields(4)),
      currencyUnit = toOptionString(fields(5)),
      gdpUsd = toOptionDouble(fields(6)),
      population = toOptionDouble(fields(7)),
      gdpPerCapita = toOptionDouble(fields(8)),
      inflationRate = toOptionDouble(fields(9)),
      unemploymentRate = toOptionDouble(fields(10)),
      fdiPctGdp = toOptionDouble(fields(11)),
      co2EmissionsKt = toOptionDouble(fields(12)),
      energyUsePerCapita = toOptionDouble(fields(13)),
      renewableEnergyPct = toOptionDouble(fields(14)),
      forestAreaPct = toOptionDouble(fields(15)),
      electricityAccessPct = toOptionDouble(fields(16)),
      lifeExpectancy = toOptionDouble(fields(17)),
      childMortality = toOptionDouble(fields(18)),
      schoolEnrollmentSecondary = toOptionDouble(fields(19)),
      healthExpenditurePctGdp = toOptionDouble(fields(20)),
      hospitalBedsPer1000 = toOptionDouble(fields(21)),
      physiciansPer1000 = toOptionDouble(fields(22)),
      internetUsagePct = toOptionDouble(fields(23)),
      mobileSubscriptionsPer100 = toOptionDouble(fields(24)),
      calculatedGdpPerCapita = toOptionDouble(fields(25)),
      realEconomicGrowthIndicator = toOptionDouble(fields(26)),
      econOpportunityIndex = toOptionDouble(fields(27)),
      co2EmissionsPerCapitaTons = toOptionDouble(fields(28)),
      co2IntensityPerMillionGdp = toOptionDouble(fields(29)),
      greenTransitionScore = toOptionDouble(fields(30)),
      ecologicalPreservationIndex = toOptionDouble(fields(31)),
      renewableEnergyEfficiency = toOptionDouble(fields(32)),
      humanDevelopmentComposite = toOptionDouble(fields(33)),
      healthcareCapacityIndex = toOptionDouble(fields(34)),
      digitalConnectivityIndex = toOptionDouble(fields(35)),
      healthDevelopmentRatio = toOptionDouble(fields(36)),
      educationHealthRatio = toOptionDouble(fields(37)),
      yearsSince2000 = toOptionDouble(fields(38)),
      yearsSinceCentury = toOptionDouble(fields(39)),
      isPandemicPeriod = toOptionDouble(fields(40)),
      humanDevelopmentIndex = toOptionDouble(fields(41)),
      climateVulnerabilityIndex = toOptionDouble(fields(42)),
      digitalReadinessScore = toOptionDouble(fields(43)),
      governanceQualityIndex = toOptionDouble(fields(44)),
      globalResilienceScore = toOptionDouble(fields(45)),
      globalDevelopmentResilienceIndex = toOptionDouble(fields(46))
    )
  }.toOption // Creates Some(Record) on success, None on failure

  /** Loads the CSV file and returns a List of Record objects.
   *
   * @param resourceName Path to the CSV file
   * @param skipLines    Number of header / metadata lines to ignore. skips header only as default
   */
  def loadCsv(resourceName: String, skipLines: Int = 1): List[Record] = {
    Using(Source.fromFile(resourceName)) { source =>
      source.getLines()
        .drop(skipLines)              // Skip header/metadata lines
        .flatMap(parseRecord)         // Parse only valid rows
        .toList
    }.getOrElse {
      println(s"Error: Could not read file at '$resourceName'.")
      List.empty
    }
  }



  // Helper case classes to hold the results of analyses.
  case class CountryScore(name: String, score: Double)
  case class ForestLoss(name: String, lossPercentage: Double)

  // A container for the maximum values needed to normalize scores in Question 2.
  private case class NormalizationFactors(
                                           maxLife: Option[Double],
                                           maxMortality: Option[Double],
                                           maxSchool: Option[Double],
                                           maxHealthCap: Option[Double],
                                           maxHealthDev: Option[Double]
                                         )

  /**
   * Main application object that orchestrates the data loading and analysis.
   */
  object MyProgram {

    @main def main(args: String*): Unit = {
      val file = "src/main/resources/Global_Development_Indicators_2000_2020.csv"
      val records = DataLoader.loadCsv(file, skipLines = 1009) // To skip the first 1009 lines of data

      if (records.isEmpty) {
        println("No data to analyze. Exiting program.")
      } else {
        // Run each question in sequence
        runQuestion1(records)
        runQuestion2(records)
        runQuestion3(records)
      }
    }


    // --- Question 1: Find the single highest life expectancy recorded. ---
    private def runQuestion1(records: Iterable[Record]): Unit = {
      println("--- Question 1: Highest Life Expectancy ---")
      // `maxByOption` safely finds the record with the highest value, returning None if all are empty.
      records.maxByOption(_.lifeExpectancy).foreach { r =>
        val lifeExpectancyStr = r.lifeExpectancy.map(le => f"$le%.2f").getOrElse("N/A")
        val countryStr = r.countryName.getOrElse("Unknown Country")
        println(f"🌍 Highest life expectancy: $lifeExpectancyStr in $countryStr (${r.year})")
      }
      println("\n" + "=" * 50)
    }

    // --- Question 2: Find the best country based on a composite health & education score. ---
    private def runQuestion2(records: Iterable[Record]): Unit = {
      println("\n--- Question 2: Best Country for Health & Education ---")
      // Step 1: Efficiently find the max values for normalization in a single pass.
      val factors = records.foldLeft(NormalizationFactors(None, None, None, None, None)) { (acc, r) =>
        // Helper to find the max of two Option[Double] values.
        def maxOption(a: Option[Double], b: Option[Double]): Option[Double] = (a, b) match {
          case (Some(va), Some(vb)) => Some(math.max(va, vb))
          case (Some(_), None) => a
          case (None, Some(_)) => b
          case _ => None
        }

        acc.copy(
          maxLife = maxOption(acc.maxLife, r.lifeExpectancy),
          maxMortality = maxOption(acc.maxMortality, r.childMortality),
          maxSchool = maxOption(acc.maxSchool, r.schoolEnrollmentSecondary),
          maxHealthCap = maxOption(acc.maxHealthCap, r.healthcareCapacityIndex),
          maxHealthDev = maxOption(acc.maxHealthDev, r.healthDevelopmentRatio)
        )
      }
      // Step 2: The core optimization. Group all records by country to avoid re-scanning.
      // Grouping all records by country once to avoid redundant traversals in scoring models
      val recordsByCountry = records.groupBy(_.countryName)

      // Step 3: Calculate scores for both models using the pre-grouped data.
      // `collect` is used to safely handle Option[String] keys from the groupBy map.
      val unbiasedScores = recordsByCountry.collect { case (Some(name), recs) => calculateUnbiasedScore(name, recs, factors) }
      val biasedScores = recordsByCountry.collect { case (Some(name), recs) => calculateBiasedScore(name, recs, factors) }

      // Step 4: Print the results.
      printBestCountry("--- Unbiased Analysis (Pessimistic: Missing Data = 0 Score) ---", unbiasedScores)
      println()
      printBestCountry("--- Biased Analysis (Optimistic: Averages Only Available Data per Metric) ---", biasedScores)
      println("\n" + "=" * 50)
    }

    // Helper to print the result of a scoring analysis.
    private def printBestCountry(title: String, scores: Iterable[CountryScore]): Unit = {
      println(title)
      scores.maxByOption(_.score) match {
        case Some(country) => println(f"🏆 Best country: ${country.name} - Avg Score: ${country.score}%.1f")
        case None => println("Could not determine a best country.")
      }
    }

    // Calculates a "pessimistic" score where missing data for a year contributes zero to that year's score.
    private def calculateUnbiasedScore(countryName: String, records: Iterable[Record], factors: NormalizationFactors): CountryScore = {
      // Compute normalized score per metric; assigns 0 if data is missing
      val scores = records.map { r =>
        def normalize(valueOpt: Option[Double], maxOpt: Option[Double]): Double =
          (for {value <- valueOpt; max <- maxOpt if max > 0} yield (value / max) * 100).getOrElse(0.0)

        // For mortality, a lower value is better, so the score is inverted (1 - normalized_value).
        val mortalityScore = (for {m <- r.childMortality; max <- factors.maxMortality if max > 0} yield (1 - (m / max)) * 100).getOrElse(0.0)
        normalize(r.lifeExpectancy, factors.maxLife) + mortalityScore + normalize(r.schoolEnrollmentSecondary, factors.maxSchool) + normalize(r.healthcareCapacityIndex, factors.maxHealthCap) + normalize(r.healthDevelopmentRatio, factors.maxHealthDev)
      }
      val avgScore = if (scores.nonEmpty) scores.sum / scores.size else 0.0
      CountryScore(countryName, avgScore)
    }

    // Calculates an "optimistic" score that averages only the available data points for each metric across all years.
    private def calculateBiasedScore(countryName: String, records: Iterable[Record], factors: NormalizationFactors): CountryScore = {
      def computeMetricScore(values: Iterable[Option[Double]], maxOpt: Option[Double], invert: Boolean = false): Double =
        maxOpt match {
          case Some(max) if max > 0 =>
            val valid = values.flatten // Get only the non-empty values for this metric
            if (valid.nonEmpty) {
              val normalized = valid.map(v => (v / max) * 100)
              val scores = if (invert) normalized.map(100 - _) else normalized
              scores.sum / scores.size // Average the available scores
            } else 0.0
          case _ => 0.0
        }

      val totalScore =
        computeMetricScore(records.map(_.lifeExpectancy), factors.maxLife) +
          computeMetricScore(records.map(_.childMortality), factors.maxMortality, invert = true) +
          computeMetricScore(records.map(_.schoolEnrollmentSecondary), factors.maxSchool) +
          computeMetricScore(records.map(_.healthcareCapacityIndex), factors.maxHealthCap) +
          computeMetricScore(records.map(_.healthDevelopmentRatio), factors.maxHealthDev)

      CountryScore(countryName, totalScore)
    }

    // --- Question 3: Find the country with the greatest percentage point loss in forest area. ---
    private def runQuestion3(records: Iterable[Record]): Unit = {
      println("\n--- Question 3: Highest Forest Area Loss ---")
      val forestLosses = records
        .groupBy(_.countryName)
        // Use `collect` to process only countries with data for more than one year.
        .collect { case (Some(country), recs) if recs.size > 1 =>
          // Efficiently find the records for the earliest and latest years without sorting.
          // Identify earliest and latest year entries to calculate change in forest area
          val firstRecord = recs.minBy(_.year)
          val lastRecord = recs.maxBy(_.year)
          // Use a for-comprehension for an elegant, safe way to calculate the loss.
          // The code inside only runs if both `startForest` and `endForest` have values.
          for {
            startForest <- firstRecord.forestAreaPct
            endForest <- lastRecord.forestAreaPct
          } yield ForestLoss(country, startForest - endForest)
        }
        .flatten // Flattens the Iterable[Option[ForestLoss]] into Iterable[ForestLoss].

      // Find and print the country with the highest loss.
      forestLosses.maxByOption(_.lossPercentage).foreach { highestLoss =>
        println(f"🌲 Top country with highest forest area loss: ${highestLoss.name} with a loss of ${highestLoss.lossPercentage}%.2f%%")

      }
    }
  }

}
