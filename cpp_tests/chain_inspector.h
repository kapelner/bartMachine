// Compares everything a chain keeps up to date from step to step with what it should be, computed from scratch
#ifndef BART_CHAIN_INSPECTOR_H
#define BART_CHAIN_INSPECTOR_H

#include "bart_chain.h"

#include <algorithm>
#include <functional>
#include <set>
#include <string>

namespace bart {

struct ChainInspector {
  // The probabilities with which the predictors are drawn for splits now, by predictor
  static const std::vector<double>& split_probabilities(const Chain& c) { return c.split_prior_; }
  // An empty string if all is well, else what is wrong
  static std::string check(Chain& c) {
    std::string problem;
    const auto expect = [&problem](bool ok, const std::string& what) {
      if (!ok && problem.empty()) {
        problem = what;
      }
    };
    const int n = c.n_, p = c.x_->p();
    expect(c.step_ == Step::none && c.proposal_ == nullptr && !c.daughters_lack_records_, "a proposal is left over");
    std::vector<double> fits(n, 0.0);
    std::size_t num_nodes = 0, num_leaves = 0;
    for (const Tree& tree : c.trees_) {
      std::vector<int> all(n);
      for (int i = 0; i < n; i++) {
        all[i] = i;
      }
      std::set<int> slots;
      const std::function<void(Node*, const std::vector<int>&, std::set<int>)> walk = [&](Node* node, const std::vector<int>& records,
                                                                                          std::set<int> path) {
        num_nodes++;
        expect(node->records() == records && node->n == static_cast<int>(records.size()), "a node's records");
        expect(!records.empty(), "an empty node");
        if (node->num_predictors >= 0 || node->predictors) {
          const std::vector<int> possible = split_predictors(c, records, path);
          expect(node->num_predictors < 0 || node->num_predictors == static_cast<int>(possible.size()), "the number of predictors");
          expect(!node->predictors || *node->predictors == possible, "the list of predictors");
        }
        if (node->is_leaf) {
          num_leaves++;
          expect(node->left == nullptr && node->right == nullptr, "a leaf with daughters");
          expect(slots.insert(node->slot).second && node->slot < static_cast<int>(tree.value.size()), "a leaf's slot");
          expect(tree.value[node->slot] == node->leaf_value && std::isfinite(node->leaf_value), "a leaf's value");
          for (int i : records) {
            expect(tree.leaf_of[i] == node->slot, "the leaf of a record");
            fits[i] += node->leaf_value;
          }
          return;
        }
        const int j = node->split_attribute;
        expect(node->left->parent == node && node->right->parent == node && node->left->depth == node->depth + 1 &&
                   node->right->depth == node->depth + 1, "the links between nodes");
        if (j < 0 || j >= p) {
          expect(false, "a split attribute");
          return;
        }
        const std::vector<int> possible = split_predictors(c, records, path);
        expect(std::binary_search(possible.begin(), possible.end(), j), "a split on a predictor that cannot split the node");
        expect(c.is_possible_rule(node), "an impossible split value");
        std::vector<int> left, right;
        for (int i : records) {
          const double v = c.x_->column(j)[i];
          ((std::isnan(v) ? !node->missing_right : v <= node->split_value) ? left : right).push_back(i);
        }
        path.insert(j);
        walk(node->left, left, path);
        walk(node->right, right, path);
      };
      walk(tree.root, all, {});
      for (std::uint16_t slot : tree.free_slots) {
        expect(slots.insert(slot).second, "a free slot that is in use");
      }
      expect(slots.size() == tree.value.size(), "lost slots");
    }
    expect(num_nodes + c.free_nodes_.size() == c.nodes_.size(), "lost nodes");
    expect(static_cast<int>(num_leaves) == c.num_leaves_[c.iteration_], "the number of leaves");
    for (int i = 0; i < n; i++) {
      double residual = c.residuals_[i];
      if (c.not_in_residuals_ != nullptr) {
        residual -= c.not_in_residuals_->value[c.not_in_residuals_->leaf_of[i]];
      }
      const double total = c.y_trans_[i] - residual;
      expect(std::fabs(total - fits[i]) <= 1e-9 * (1 + std::fabs(fits[i])), "the sum of the fits");
    }
    expect(c.sigsq_ > 0 && std::isfinite(c.sigsq_), "sigma^2");
    return problem;
  }

 private:
  // straight from the definition: two records differ, and one group holds all constrained predictors above and this one
  static std::vector<int> split_predictors(const Chain& c, const std::vector<int>& records, const std::set<int>& path) {
    std::set<int> constrained, above;
    for (const std::vector<int>& group : c.s_.interaction_groups) {
      constrained.insert(group.begin(), group.end());
    }
    for (int j : path) {
      if (constrained.count(j)) {
        above.insert(j);
      }
    }
    std::vector<int> out;
    for (int j = 0; j < c.x_->p(); j++) {
      const double* x = c.x_->column(j);
      bool differ = false;
      for (std::size_t i = 1; i < records.size(); i++) {
        differ = differ || !(x[records[i]] == x[records[i - 1]]);
      }
      bool allowed = above.empty();
      for (const std::vector<int>& group : c.s_.interaction_groups) {
        const std::set<int> members(group.begin(), group.end());
        allowed = allowed || (members.count(j) && std::includes(members.begin(), members.end(), above.begin(), above.end()));
      }
      if (differ && allowed) {
        out.push_back(j);
      }
    }
    return out;
  }
};

}  // namespace bart

#endif
