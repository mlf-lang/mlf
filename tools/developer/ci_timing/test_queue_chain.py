import unittest

from queue_chain import summarize


def segment(number, parent, added, created, merged, finish):
    def at(second):
        return f"2026-12-16T00:00:{second:02d}Z"

    repo = {"full_name": "mlf-lang/mlf", "id": 1}
    head = f"{number:040x}"
    identity = {"head_sha": head, "run_attempt": 1, "status": "completed"}
    run = dict(identity, id=number, workflow_id=9, repository=repo, event="merge_group",
               path=".github/workflows/ci.yml", created_at=at(created), run_started_at=at(created),
               conclusion="success", head_branch=f"gh-readonly-queue/main/pr-{number}-{parent}")
    pull = {"number": number, "merged": True, "state": "closed", "commits": 1,
            "base": {"repo": repo, "ref": "main"}, "merge_commit_sha": head, "merged_at": at(merged)}
    events = [{"id": 10 * number + i, "event": event, "created_at": at(t),
               "commit_id": head if event == "merged" else None}
              for i, (event, t) in enumerate([("added_to_merge_queue", added),
                                              ("removed_from_merge_queue", merged - 1),
                                              ("merged", merged)])]

    def job(index, name, start, end, skip=False):
        return dict(identity, run_id=number, id=10 * number + index, name=name,
                    labels=["ubuntu-24.04"], runner_name="runner", runner_id=None if skip else 15,
                    started_at=at(start), completed_at=at(end),
                    conclusion="skipped" if skip else "success")

    rows = [job(0, "lane", created, finish - 2), job(1, "PR gate", finish - 1, finish),
            job(2, "excluded", created + 1, created, True)]
    return {"pull": pull, "timeline": events, "run": run, "jobs": [{"total_count": 3, "jobs": rows}],
            "commits": [{"sha": head, "parents": [{"sha": parent}]}]}


def example():
    first = segment(1, "f" * 40, 0, 1, 12, 19)
    second = segment(2, first["run"]["head_sha"], 2, 4, 12, 11)
    return [first, second]


class QueueChainTests(unittest.TestCase):
    def test_later_head_finished_first(self):
        result = summarize(example())
        self.assertEqual((result["pulls"], result["merge_timestamps"]), (2, 1))
        self.assertEqual(result["enqueue_to_last_merge"], 12)
        self.assertEqual(result["own_gate_after_merge"], [1])
        self.assertEqual(result["rows"][0]["same_second_tip"], 2)
        self.assertEqual([j["active_seconds"] for j in result["rows"][0]["post_merge_jobs"]], [5, 1])
        self.assertEqual([j["started_after_merge"] for j in result["rows"][0]["post_merge_jobs"]],
                         [False, True])
        metrics = result["measurements_seconds"]
        self.assertEqual(metrics["enqueue_to_merge"]["p50"], 11)
        self.assertEqual(metrics["creation_to_gate"]["p95"], 18)
        self.assertEqual(metrics["runner_seconds"]["observed_sum"], 23)
        self.assertEqual(metrics["post_merge_runner_seconds"]["observed_sum"], 6)

    def test_two_commits_and_split_pages(self):
        row = example()[1]
        row["pull"]["commits"] = 2
        segment_tip = row["commits"][0]
        row["commits"].append({"sha": "b" * 40, "parents": segment_tip["parents"]})
        segment_tip["parents"] = [{"sha": "b" * 40}]
        jobs = row["jobs"][0]["jobs"]
        row["jobs"] = [{"total_count": 3, "jobs": part} for part in (jobs[2:], jobs[:2])]
        result = summarize([row])
        self.assertEqual(result["own_gate_after_merge"], [])
        self.assertEqual(result["rows"][0]["post_merge_runner_seconds"], 0)

    def test_mismatches(self):
        changes = [
            ("wrong SHA", lambda x: x["pull"].update(merge_commit_sha="a" * 40)),
            ("rejected PR", lambda x: x["pull"].update(merged=False)),
            ("other base", lambda x: x["pull"]["base"].update(ref="other")),
            ("wrong queue", lambda x: x["run"].update(head_branch="main")),
            ("wrong workflow", lambda x: x["run"].update(path="unknown.yml")),
            ("wrong attempt", lambda x: x["run"].update(run_attempt=2)),
            ("wrong event", lambda x: x["run"].update(event="push")),
            ("unmerged", lambda x: x["run"].update(conclusion="cancelled")),
            ("late arrival", lambda x: x["timeline"][0].update(created_at=x["pull"]["merged_at"])),
            ("repeated entry", lambda x: x["timeline"].append(x["timeline"][0])),
            ("timeline from other PR", lambda x: x["timeline"][-1].update(commit_id="0" * 40)),
            ("far away removal", lambda x: x["timeline"][1].update(created_at=x["run"]["created_at"])),
            ("missing page", lambda x: x["jobs"][0].update(total_count=4)),
            ("no assignment", lambda x: x["jobs"][0]["jobs"][0].update(runner_id=None)),
            ("wrong job attempt", lambda x: x["jobs"][0]["jobs"][0].update(run_attempt=2)),
            ("missing gate", lambda x: x["jobs"][0]["jobs"][1].update(name="renamed gate")),
            ("two gates", lambda x: x["jobs"][0]["jobs"][0].update(name="PR gate")),
            ("mixed selection", lambda x: x["jobs"][0]["jobs"][0].update(labels=["different"])),
            ("foreign job", lambda x: x["jobs"][0]["jobs"][0].update(run_id=11)),
            ("foreign parent", lambda x: x["commits"][0]["parents"][0].update(sha="e" * 40)),
            ("two parents", lambda x: x["commits"][0]["parents"].append({"sha": "d" * 40})),
            ("cycle", lambda x: x["commits"][0]["parents"][0].update(sha=x["run"]["head_sha"])),
            ("commits missing", lambda x: x["pull"].update(commits=2)),
        ]
        for label, change in changes:
            with self.subTest(label=label), self.assertRaises(ValueError):
                pair = example()
                change(pair[1])
                summarize(pair)

    def test_unexplained_early_merge_and_order(self):
        a, b = example()
        for rows in ([], [a], [b, a], [a, b, b], [a, segment(3, "7" * 40, 3, 4, 12, 11)]):
            with self.assertRaises(ValueError):
                summarize(rows)


if __name__ == "__main__":
    unittest.main()
