;;; kibela-queries.el --- GraphQL queries and mutations for Kibela  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Mugijiru

;; Author: mugijiru <106833+mugijiru@users.noreply.github.com>
;; Maintainer: mugijiru <106833+mugijiru@users.noreply.github.com>
;; URL: https://github.com/mugijiru/emacs-kibela
;; Version: 2.0.0
;; Keywords: kibela, tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Kibela GraphQL queries and mutations module

;;; Code:

(require 'graphql)

(defconst kibela-graphql-query-group-notes-prev
  (graphql-query
   (:arguments
    (($id . ID!) ($perPage . Int!) ($cursor . String))
    (group
     :arguments ((id . ($ id)))
     (notes
      :arguments
      ((last . ($ perPage))
       (before . ($ cursor))
       (orderBy . ((field . CONTENT_UPDATED_AT) (direction . DESC))))
      (pageInfo hasNextPage hasPreviousPage)
      (edges
       cursor
       (node id title content contentUpdatedAt coediting canBeUpdated url))))))
  "Query to retrieve notes preceding the specified note within a group.
Used for pagination in the group's note list.")

(defconst kibela-graphql-query-group-notes-next
  (graphql-query
   (:arguments
    (($id . ID!) ($perPage . Int!) ($cursor . String))
    (group
     :arguments ((id . ($ id)))
     (notes
      :arguments
      ((first . ($ perPage))
       (after . ($ cursor))
       (orderBy . ((field . CONTENT_UPDATED_AT) (direction . DESC))))
      (pageInfo hasNextPage hasPreviousPage)
      (edges
       cursor
       (node id title content contentUpdatedAt coediting canBeUpdated url))))))
  "Query to retrieve notes within a group.")

(defconst kibela-graphql-query-recent-browsing-notes-prev
  (graphql-query
   (:arguments
    (($perPage . Int!) ($cursor . String))
    (noteBrowsingHistories
     :arguments
     ((last . ($ perPage)) (before . ($ cursor)))
     (pageInfo hasNextPage hasPreviousPage)
     (edges
      cursor
      (node
       (note id title content contentUpdatedAt coediting canBeUpdated url))))))
  "Query to retrieve recently viewed notes.
Used for pagination.")

(defconst kibela-graphql-query-recent-browsing-notes-next
  (graphql-query
   (:arguments
    (($perPage . Int!) ($cursor . String))
    (noteBrowsingHistories
     :arguments
     ((first . ($ perPage)) (after . ($ cursor)))
     (pageInfo hasNextPage hasPreviousPage)
     (edges
      cursor
      (node
       (note id title content contentUpdatedAt coediting canBeUpdated url))))))
  "Query to retrieve recently viewed notes.")

(defconst kibela-graphql-query-note
  (graphql-query
   (:arguments
    (($id . ID!))
    (note
     :arguments
     ((id . ($ id)))
     title
     content
     coediting
     canBeUpdated
     isLikedByCurrentUser
     url
     (groups id name)
     (folders
      :arguments ((first . 100)) (edges (node id fullName (group id name)))))))
  "Query to retrieve a Note.")

(defconst kibela-graphql-query-default-group
  (graphql-query ((defaultGroup id name)))
  "Query to retrieve the default posting group.")

(defconst kibela-graphql-query-note-templates
  (graphql-query
   ((noteTemplates
     :arguments ((first . 100))
     (edges
      (node
       id
       name
       title
       evaluatedTitle
       content
       (groups id name)
       (folders id fullName evaluatedFullName (group id name)))))))
  "Query to retrieve a list of note templates.")

(defconst kibela-graphql-mutation-create-note
  (graphql-mutation
   (:arguments
    (($input . CreateNoteInput!))
    (createNote :arguments ((input . ($ input))) (note title content))))
  "Query to create a note.")

(defconst kibela-graphql-mutation-update-note
  (graphql-mutation
   (:arguments
    (($input . UpdateNoteInput!))
    (updateNote :arguments ((input . ($ input))) (note title content))))
  "Query to update a note.")

(defconst kibela-graphql-mutation-like-note
  (graphql-mutation
   (:arguments
    (($input . LikeInput!))
    (like
     :arguments ((input . ($ input)))
     (likers :arguments ((first . 100)) (totalCount) (edges (node id))))))
  "Query to like a note.")

(defconst kibela-graphql-mutation-unlike-note
  (graphql-mutation
   (:arguments
    (($input . UnlikeInput!))
    (unlike
     :arguments ((input . ($ input)))
     (likers :arguments ((first . 100)) (totalCount) (edges (node id))))))
  "Query to unlike a note.")

(provide 'kibela-queries)
;;; kibela-queries.el ends here