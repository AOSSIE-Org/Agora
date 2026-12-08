package org.aossie.agora.performance

import io.gatling.core.Predef._
import io.gatling.core.action.Action
import io.gatling.core.action.builder.ActionBuilder
import io.gatling.core.session.Session
import io.gatling.core.structure.ScenarioContext
import io.gatling.core.stats.StatsEngine
import io.gatling.commons.stats.Status
import org.aossie.agora.model._
import org.aossie.agora.votecounter.Borda
import spire.math.Rational

class BordaActionBuilder(
    election: Election[Candidate, PreferenceBallot],
    candidates: List[Candidate]
) extends ActionBuilder {

  override def build(ctx: ScenarioContext, next: Action): Action =
    new BordaAction(
      ctx.coreComponents.statsEngine,
      election,
      candidates,
      next
    )

}

class BordaAction(
    statsEngine: StatsEngine,
    election: Election[Candidate, PreferenceBallot],
    candidates: List[Candidate],
    next: Action
) extends Action {

  override def name: String = "Borda Vote Counting"

  override def execute(session: Session): Unit = {
    val start = System.currentTimeMillis()

    val status =
      try {
        Borda.winners(election, candidates, candidates.length)
        Status("OK")
      } catch {
        case _: Exception => Status("KO")
      }

    val end = System.currentTimeMillis()

    statsEngine.logResponse(
      session.scenario,
      List.empty,
      name,
      start,
      end,
      status,
      None,
      None
    )

    next ! session
  }

}

class VoteCountingSimulation extends Simulation {

  private val candidates = List(
    new Candidate("Alice"), new Candidate("Bob"), new Candidate("Charlie"), new Candidate("David"),
    new Candidate("Emma")
  )

  private val ballots: Seq[PreferenceBallot[Candidate]] =
    (1 to 1000).map { id =>
      val offset      = id % candidates.length
      val preferences =
        candidates.drop(offset) ++ candidates.take(offset)

      new PreferenceBallot[Candidate](
        preferences,
        id,
        Rational(1, 1)
      )
    }

  private val election: Election[Candidate, PreferenceBallot] =
    Election[Candidate, PreferenceBallot](ballots)

  private val voteCountingScenario =
    scenario("Borda Vote Counting")
      .repeat(100) {
        exec(new BordaActionBuilder(election, candidates))
      }

  setUp(
    voteCountingScenario.inject(atOnceUsers(10))
  )

}
