"""
Stop opting existing and new chats into automatic goals.
"""

import sqlalchemy as sa
from alembic import op

revision = "0009_manual_goals"
down_revision = "0008_token_usage"
branch_labels = None
depends_on = None


def upgrade() -> None:
    op.alter_column("chats", "goal_enabled", server_default=sa.false())
    op.execute(
        "UPDATE chats SET goal_enabled = false WHERE goal_enabled AND "
        "(goal->>'status' IS NULL OR goal->>'status' NOT IN ('active', 'pending'))"
    )


def downgrade() -> None:
    op.alter_column("chats", "goal_enabled", server_default=sa.true())
