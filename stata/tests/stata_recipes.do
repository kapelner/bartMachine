* The recipes of the Agent Skill (skills/bartmachine/references/recipes_stata.md), as one do-file, from start to end
python:
import subprocess, sys, sfi
repo = sfi.Macro.getGlobal("BM_REPO")
subprocess.run([sfi.Macro.getGlobal("BM_PYTHON"), repo + "/scripts/dev/extract_recipes.py", "stata", repo + "/skills/bartmachine/references/recipes_stata.md",
                "recipes_stata.do"], check=True)
end
do recipes_stata.do
